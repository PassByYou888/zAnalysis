unit _407_PickForm;

{

  407 PickRoute - what a pick walk really costs in metres and seconds.

  Rebuilt from the surviving exe, five page shots, 407_rows.csv and ledger.csv.
  The CSV holds eight orders walked three ways (24 rows): stops, distance in
  metres, seconds, and whether the order had to be split into waves.

  Route R1  shortest straight line between stops
  Route R2  walk in bin order, no backtracking
  Route R3  merge into waves, fewer trips but longer walks

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils,
  System.Generics.Collections,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Grids,
  Vcl.Imaging.pngimage, Vcl.Imaging.jpeg;

const
  DemoFolder = '_407_PickRoute';
  OrderCount = 8;

  clBack = TColor($0028221E);
  clCard = TColor($00312A25);
  clInk = TColor($00F3EDE6);
  clMuted = TColor($00A5988B);
  clAccent = TColor($00C5D14F);
  clWarm = TColor($003FA0E2);
  clGood = TColor($007AC063);

type
  TOrder = record
    Id: string;
    Stops: Integer;
    Split: Boolean;
    Distance: array[0..2] of Double;
    Seconds: array[0..2] of Integer;
  end;

  TPickForm = class(TForm)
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
    procedure DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
      State: TGridDrawState);
    procedure PaintRoute(Sender: TObject);
  private
    FOrders: array[0..OrderCount - 1] of TOrder;
    FPage: Integer;
    FFaults: Integer;
    FDataDir: string;
    FRefMoney: Double;
    FLoad: Integer;
    procedure LoadRows;
    procedure LoadLedger;
    function TotalSeconds(const ARoute: Integer): Integer;
    function TotalDistance(const ARoute: Integer): Double;
    function SplitCount: Integer;
    function WorstOrder: Integer;
    function ExtraSeconds(const ARoute: Integer): Integer;
    function RouteName(const ARoute: Integer): string;
    function FindOrder(const AId: string): Integer;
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
    function SecondsOf(const AIndex, ARoute: Integer): Integer;
    function RefMoney: Double;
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

function SignText(const AValue: Integer): string;
begin
  if AValue > 0 then Result := '+' + IntToStr(AValue)
  else Result := IntToStr(AValue);
end;

procedure TPickForm.FormCreate(Sender: TObject);
begin
  FPage := 0;
  FFaults := 0;
  FLoad := 0;
  FRefMoney := 0;
  FDataDir := DemoExeDir;
  memWhy.Color := clCard;
  memNote.Color := clCard;
  sgMain.ColWidths[0] := 150;
  sgMain.ColWidths[1] := 80;
  sgMain.ColWidths[2] := 110;
  sgMain.ColWidths[3] := 110;
  sgMain.ColWidths[4] := 110;
  sgMain.ColWidths[5] := 130;
  sgMain.ColWidths[6] := 120;
  sgRoute.ColWidths[0] := 180;
  sgRoute.ColWidths[1] := 110;
  sgRoute.ColWidths[2] := 120;
  sgRoute.ColWidths[3] := 130;
  sgRoute.ColWidths[4] := 150;
  sgLedger.ColWidths[0] := 180;
  sgLedger.ColWidths[1] := 110;
  sgLedger.ColWidths[2] := 130;
  sgLedger.ColWidths[3] := 150;
  sgLedger.ColWidths[4] := 220;
end;

procedure TPickForm.LoadRows;
var
  Lines: TStringList;
  F: TArray<string>;
  I, Idx, R: Integer;
  Key, Sheet, OrderId, RouteKey: string;
begin
  FLoad := 0;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(DemoOutFile('407_rows', '.csv'), TEncoding.UTF8);
    for I := 1 to Lines.Count - 1 do
      begin
        F := Lines[I].Split([',']);
        if Length(F) < 6 then Continue;
        OrderId := Trim(F[0]);
        RouteKey := Trim(F[1]);
        Idx := FindOrder(OrderId);
        if Idx < 0 then
          begin
            if FLoad >= OrderCount then Continue;
            Idx := FLoad;
            Inc(FLoad);
            FOrders[Idx].Id := OrderId;
            FOrders[Idx].Stops := StrToIntDef(Trim(F[2]), 0);
            FOrders[Idx].Split := SameText(Trim(F[5]), 'split');
          end;
        R := StrToIntDef(Copy(RouteKey, 2, MaxInt), 1);
        if (R < 1) or (R > 3) then Continue;
        FOrders[Idx].Distance[R - 1] := StrToFloatDef(Trim(F[3]), 0);
        FOrders[Idx].Seconds[R - 1] := StrToIntDef(Trim(F[4]), 0);
      end;
  finally
    Lines.Free;
  end;
  Key := '';
  Sheet := Key;
  if FLoad = 0 then
    raise Exception.Create('407_rows.csv missing or empty: ' + FDataDir);
end;

procedure TPickForm.LoadLedger;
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

function TPickForm.FindOrder(const AId: string): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to FLoad - 1 do
    if FOrders[I].Id = AId then Exit(I);
end;

function TPickForm.TotalSeconds(const ARoute: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Inc(Result, FOrders[I].Seconds[ARoute - 1]);
end;

function TPickForm.TotalDistance(const ARoute: Integer): Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do Result := Result + FOrders[I].Distance[ARoute - 1];
end;

function TPickForm.SplitCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FLoad - 1 do
    if FOrders[I].Split then Inc(Result);
end;

function TPickForm.WorstOrder: Integer;
var
  I, Best: Integer;
  Gap, MaxGap: Double;
begin
  Result := 0;
  MaxGap := -1;
  for I := 0 to FLoad - 1 do
    begin
      Gap := FOrders[I].Seconds[2] - FOrders[I].Seconds[0];
      if Gap > MaxGap then
        begin
          MaxGap := Gap;
          Result := I;
        end;
    end;
  Best := Result;
  Result := Best;
end;

function TPickForm.ExtraSeconds(const ARoute: Integer): Integer;
begin
  Result := TotalSeconds(ARoute) - TotalSeconds(1);
end;

function TPickForm.RouteName(const ARoute: Integer): string;
begin
  case ARoute of
    1: Result := 'R1 最短直线';
    2: Result := 'R2 库位顺序';
  else
    Result := 'R3 波次合并';
  end;
end;

procedure TPickForm.Boot;
begin
  LoadRows;
  LoadLedger;
  lblK1V.Caption := IntToStr(FLoad);
  lblK2V.Caption := IntToStr(SplitCount);
  lblK3V.Caption := FormatFloat('#,##0', TotalSeconds(1));
  lblK4V.Caption := FOrders[WorstOrder].Id;
  FillMain;
  FillRoute(1);
  FillLedger;
  FillDetail;
end;

procedure TPickForm.FillMain;
var
  I, Row: Integer;
begin
  sgMain.RowCount := FLoad + 1;
  sgMain.Cells[0, 0] := '订单 / 站点';
  sgMain.Cells[1, 0] := '站点';
  sgMain.Cells[2, 0] := 'R1 秒';
  sgMain.Cells[3, 0] := 'R2 秒';
  sgMain.Cells[4, 0] := 'R3 秒';
  sgMain.Cells[5, 0] := 'R3 多走';
  sgMain.Cells[6, 0] := '动作';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgMain.Cells[0, Row] := FOrders[I].Id;
      sgMain.Cells[1, Row] := IntToStr(FOrders[I].Stops);
      sgMain.Cells[2, Row] := IntToStr(FOrders[I].Seconds[0]);
      sgMain.Cells[3, Row] := IntToStr(FOrders[I].Seconds[1]);
      sgMain.Cells[4, Row] := IntToStr(FOrders[I].Seconds[2]);
      sgMain.Cells[5, Row] := SignText(FOrders[I].Seconds[2] - FOrders[I].Seconds[0]);
      if FOrders[I].Seconds[2] > FOrders[I].Seconds[0] + 30 then
        sgMain.Cells[6, Row] := '拆波次'
      else
        sgMain.Cells[6, Row] := '同路';
    end;
  lblWin2.Caption := Format('R1 %s 秒 · R2 %s 秒 · R3 %s 秒',
    [FormatFloat('#,##0', TotalSeconds(1)), FormatFloat('#,##0', TotalSeconds(2)),
     FormatFloat('#,##0', TotalSeconds(3))]);
  if FRefMoney > 0 then
    lblWin3.Caption := Format('本机复算 %s 秒 · 台账基线 %s 秒 · 波次合并多走 %s 秒',
      [FormatFloat('#,##0', TotalSeconds(1)), FormatFloat('#,##0', FRefMoney),
       FormatFloat('#,##0', ExtraSeconds(3))])
  else
    lblWin3.Caption := Format('波次合并多走 %d 秒，但少跑 %d 趟',
      [ExtraSeconds(3), SplitCount]);
end;

procedure TPickForm.FillRoute(const ARoute: Integer);
var
  I, Row: Integer;
begin
  sgRoute.RowCount := FLoad + 1;
  sgRoute.Cells[0, 0] := '订单';
  sgRoute.Cells[1, 0] := '站点';
  sgRoute.Cells[2, 0] := '距离（米）';
  sgRoute.Cells[3, 0] := '工时（秒）';
  sgRoute.Cells[4, 0] := '相对 R1';
  for I := 0 to FLoad - 1 do
    begin
      Row := I + 1;
      sgRoute.Cells[0, Row] := FOrders[I].Id;
      sgRoute.Cells[1, Row] := IntToStr(FOrders[I].Stops);
      sgRoute.Cells[2, Row] := Format('%.0f', [FOrders[I].Distance[ARoute - 1]]);
      sgRoute.Cells[3, Row] := IntToStr(FOrders[I].Seconds[ARoute - 1]);
      if ARoute = 1 then
        sgRoute.Cells[4, Row] := '基准'
      else
        sgRoute.Cells[4, Row] := SignText(FOrders[I].Seconds[ARoute - 1] - FOrders[I].Seconds[0]) + ' 秒';
    end;
  case ARoute of
    1: lblRouteCap.Caption := 'R1 · 最短直线：两点之间直着走，距离最短';
    2: lblRouteCap.Caption := 'R2 · 库位顺序：按货架顺序走，少回头';
  else
    lblRouteCap.Caption := 'R3 · 波次合并：几单并成一趟，路远但趟数少';
  end;
  lblRouteSub.Caption := Format('本路距离合计 %.0f 米 · 工时合计 %s 秒 · 相对 R1 %s 秒',
    [TotalDistance(ARoute), FormatFloat('#,##0', TotalSeconds(ARoute)),
     SignText(ExtraSeconds(ARoute))]);
end;

procedure TPickForm.FillLedger;
var
  I: Integer;
begin
  sgLedger.RowCount := 4;
  sgLedger.Cells[0, 0] := '走法';
  sgLedger.Cells[1, 0] := '距离合计';
  sgLedger.Cells[2, 0] := '工时合计';
  sgLedger.Cells[3, 0] := '相对 R1';
  sgLedger.Cells[4, 0] := '适用';
  I := 1;
  sgLedger.Cells[0, I] := 'R1 最短直线';
  sgLedger.Cells[1, I] := Format('%.0f 米', [TotalDistance(1)]);
  sgLedger.Cells[2, I] := IntToStr(TotalSeconds(1)) + ' 秒';
  sgLedger.Cells[3, I] := '基准';
  sgLedger.Cells[4, I] := '单件少、站点散';
  Inc(I);
  sgLedger.Cells[0, I] := 'R2 库位顺序';
  sgLedger.Cells[1, I] := Format('%.0f 米', [TotalDistance(2)]);
  sgLedger.Cells[2, I] := IntToStr(TotalSeconds(2)) + ' 秒';
  sgLedger.Cells[3, I] := SignText(ExtraSeconds(2)) + ' 秒';
  sgLedger.Cells[4, I] := '同货架集中';
  Inc(I);
  sgLedger.Cells[0, I] := 'R3 波次合并';
  sgLedger.Cells[1, I] := Format('%.0f 米', [TotalDistance(3)]);
  sgLedger.Cells[2, I] := IntToStr(TotalSeconds(3)) + ' 秒';
  sgLedger.Cells[3, I] := SignText(ExtraSeconds(3)) + ' 秒';
  sgLedger.Cells[4, I] := '多单同区、可并趟';
  memNote.Lines.Clear;
  memNote.Lines.Add('闭环怎么走');
  memNote.Lines.Add('');
  memNote.Lines.Add('1  每单按三条走法各算一遍站点、距离、工时；');
  memNote.Lines.Add('2  工时 = 距离 ÷ 0.8 米每秒 + 每站 40 秒取放；');
  memNote.Lines.Add('3  波次合并会把路走长，但一趟带多单，省的是往返；');
  memNote.Lines.Add(Format('4  今日 8 单：R1 %d 秒、R3 %d 秒，多走 %d 秒；',
    [TotalSeconds(1), TotalSeconds(3), ExtraSeconds(3)]));
  memNote.Lines.Add('5  台账记：时间、单数、拆波次单数、总工时、绕路最多的一单。');
end;

procedure TPickForm.FillDetail;
var
  I: Integer;
begin
  lstDetail.Items.Clear;
  for I := 0 to FLoad - 1 do
    lstDetail.Items.Add(Format('%s · %d 站 · R1 %d / R3 %d 秒',
      [FOrders[I].Id, FOrders[I].Stops, FOrders[I].Seconds[0], FOrders[I].Seconds[2]]));
  memWhy.Lines.Clear;
  memWhy.Lines.Add('拣一单要走多少路');
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('今日 %d 单、%d 张波次单', [FLoad, SplitCount]));
  memWhy.Lines.Add(Format('R1 直线 %s 秒', [FormatFloat('#,##0', TotalSeconds(1))]));
  memWhy.Lines.Add(Format('R2 库位顺序 %s 秒', [FormatFloat('#,##0', TotalSeconds(2))]));
  memWhy.Lines.Add(Format('R3 波次合并 %s 秒', [FormatFloat('#,##0', TotalSeconds(3))]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('R1 单件最快，R2 少回头，');
  memWhy.Lines.Add('R3 路长但一趟带多单。');
  memWhy.Lines.Add('点左侧明细看单张订单。');
end;

procedure TPickForm.ShowPage(const AIndex: Integer);
begin
  ShowPageEx(AIndex);
end;

procedure TPickForm.ShowPageEx(const AIndex: Integer);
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
  lblFoot.Caption := Format('工时 = 距离 ÷ 0.8 米每秒 + 每站 40 秒 · 第 %d / 5 页',
    [FPage + 1]);
end;

procedure TPickForm.DoNavClick(Sender: TObject);
var
  Idx: Integer;
begin
  Idx := 0;
  if Sender is TPanel then Idx := TPanel(Sender).Tag
  else if Sender is TLabel then Idx := TLabel(Sender).Tag;
  ShowPageEx(Idx);
end;

procedure TPickForm.DoDetailClick(Sender: TObject);
var
  I: Integer;
begin
  memWhy.Lines.Clear;
  I := lstDetail.ItemIndex;
  if (I < 0) or (I >= FLoad) then
    begin
      memWhy.Lines.Add('拣一单要走多少路');
      memWhy.Lines.Add('');
      memWhy.Lines.Add('R1 直线最短，单件拣选最快；');
      memWhy.Lines.Add('R2 按库位顺序，少回头，适合同区多件；');
      memWhy.Lines.Add('R3 波次合并，一趟带多单，路长但往返少。');
      Exit;
    end;
  memWhy.Lines.Add(FOrders[I].Id);
  memWhy.Lines.Add('');
  memWhy.Lines.Add(Format('%d 个站点', [FOrders[I].Stops]));
  memWhy.Lines.Add(Format('R1 %.0f 米 / %d 秒', [FOrders[I].Distance[0], FOrders[I].Seconds[0]]));
  memWhy.Lines.Add(Format('R2 %.0f 米 / %d 秒', [FOrders[I].Distance[1], FOrders[I].Seconds[1]]));
  memWhy.Lines.Add(Format('R3 %.0f 米 / %d 秒', [FOrders[I].Distance[2], FOrders[I].Seconds[2]]));
  memWhy.Lines.Add('');
  memWhy.Lines.Add('结论：同区多单并趟，单件走直线；波次合并只在趟数能省下来时才划算。');
end;

procedure TPickForm.DoCsvClick(Sender: TObject);
var
  Lines: TStringList;
  I, R: Integer;
begin
  ForceDirectories(FDataDir);
  Lines := TStringList.Create;
  try
    Lines.Add('order,route,stops,distance_m,seconds');
    for I := 0 to FLoad - 1 do
      for R := 1 to 3 do
        Lines.Add(Format('%s,R%d,%d,%.0f,%d',
          [FOrders[I].Id, R, FOrders[I].Stops,
           FOrders[I].Distance[R - 1], FOrders[I].Seconds[R - 1]]));
    Lines.SaveToFile(DemoOutFile('rows_live', '.csv'), TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('已导出 %d 行到 rows_live.csv', [FLoad * 3]);
end;

procedure TPickForm.DoLedgerClick(Sender: TObject);
var
  Lines: TStringList;
  FileName: string;
begin
  ForceDirectories(FDataDir);
  FileName := DemoOutFile('ledger_live', '.csv');
  Lines := TStringList.Create;
  try
    if FileExists(FileName) then Lines.LoadFromFile(FileName, TEncoding.UTF8)
    else Lines.Add('stamp,items,tickets,money,worst');
    Lines.Add(Format('%s,%d,%d,%d,%s',
      [FormatDateTime('yyyy-mm-dd hh:nn', Now), FLoad, SplitCount,
       TotalSeconds(1), FOrders[WorstOrder].Id]));
    Lines.SaveToFile(FileName, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
  lblFoot.Caption := Format('台账已追加：%d 单 / %d 张波次单 / %d 秒',
    [FLoad, SplitCount, TotalSeconds(1)]);
end;

procedure TPickForm.DrawMain(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  Idx := ARow - 1;
  if ACol = 4 then
    begin
      MaxV := TotalSeconds(3);
      if MaxV <= 0 then MaxV := 1;
      V := FOrders[Idx].Seconds[2];
      W := (Rect.Right - Rect.Left - 12) * Min(1, V / MaxV);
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
  if ACol = 5 then
    begin
      if FOrders[Idx].Seconds[2] > FOrders[Idx].Seconds[0] + 30 then
        C.Font.Color := clWarm
      else
        C.Font.Color := clGood;
    end;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, sgMain.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TPickForm.DrawRoute(Sender: TObject; ACol, ARow: Integer; Rect: TRect;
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
      C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
      C.Brush.Style := bsSolid;
      Exit;
    end;
  C.Brush.Color := clCard;
  C.FillRect(Rect);
  C.Font.Color := clInk;
  if (G = sgRoute) and (ACol = 4) and (Pos('-', G.Cells[ACol, ARow]) > 0) then
    C.Font.Color := clGood;
  if (G = sgLedger) and (ACol = 3) and (Pos('+', G.Cells[ACol, ARow]) > 0) then
    C.Font.Color := clWarm;
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(Rect.Left + 6, Rect.Top + 7, G.Cells[ACol, ARow]); C.Brush.Style := bsSolid;
  C.Brush.Style := bsSolid;
end;

procedure TPickForm.PaintRoute(Sender: TObject);
var
  C: TCanvas;
  W, H, I, K, X, Base, MaxV, BarW, BarH, Gap: Integer;
  V: Integer;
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
  C.Brush.Style := bsClear; C.TextOut(12, 10, Format('每单三条走法的工时（本页高亮 %s）', [RouteName(FPage)])); C.Brush.Style := bsSolid;
  MaxV := 1;
  for I := 0 to FLoad - 1 do
    for K := 0 to 2 do
      if FOrders[I].Seconds[K] > MaxV then MaxV := FOrders[I].Seconds[K];
  Base := H - 42;
  Gap := (W - 70) div Max(1, FLoad);
  BarW := Max(8, (Gap - 26) div 3);
  for I := 0 to FLoad - 1 do
    begin
      X := 40 + Gap * I;
      for K := 0 to 2 do
        begin
          BarH := Round((Base - 50) * FOrders[I].Seconds[K] / MaxV);
          if K = FPage - 1 then C.Brush.Color := clAccent
          else C.Brush.Color := TColor($00503C2C);
          C.FillRect(Rect(X + K * (BarW + 3), Base - BarH,
            X + K * (BarW + 3) + BarW, Base));
        end;
      C.Brush.Style := bsClear;
      C.Font.Color := clMuted;
      C.Brush.Style := bsClear; C.TextOut(X, Base + 8, Copy(FOrders[I].Id, 5, 4)); C.Brush.Style := bsSolid;
      V := FOrders[I].Seconds[FPage - 1];
      BarH := Round((Base - 50) * V / MaxV);
      C.Font.Color := clInk;
      C.Brush.Style := bsClear; C.TextOut(X, Base - BarH - 20, IntToStr(V)); C.Brush.Style := bsSolid;
    end;
  C.Pen.Color := TColor($00473F38);
  C.MoveTo(30, Base);
  C.LineTo(W - 12, Base);
end;

procedure TPickForm.ForceRender;
begin
  ShowPageEx(FPage);
  Repaint;
  Application.ProcessMessages;
  Update;
end;

function TPickForm.SaveWindow(const AFile: string): Boolean;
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
    Sleep(120);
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

function TPickForm.SavePages(const ADir: string): Integer;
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
        Sleep(90);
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

function TPickForm.SecondsOf(const AIndex, ARoute: Integer): Integer;
begin
  Result := FOrders[AIndex].Seconds[ARoute - 1];
end;

function TPickForm.RefMoney: Double;
begin
  Result := FRefMoney;
end;

function TPickForm.TotalControls: Integer;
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

procedure TPickForm.DumpUi(const AFile: string);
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

function TPickForm.ReportText: string;
begin
  Result :=
    Format('orders=%d', [FLoad]) + sLineBreak +
    Format('splits=%d', [SplitCount]) + sLineBreak +
    Format('seconds_r1=%d', [TotalSeconds(1)]) + sLineBreak +
    Format('seconds_r3=%d', [TotalSeconds(3)]) + sLineBreak +
    Format('ref_money=%.0f', [FRefMoney]) + sLineBreak +
    Format('worst=%s', [FOrders[WorstOrder].Id]) + sLineBreak +
    Format('controls=%d', [TotalControls]) + sLineBreak +
    Format('client=%dx%d', [ClientWidth, ClientHeight]) + sLineBreak;
end;

end.
