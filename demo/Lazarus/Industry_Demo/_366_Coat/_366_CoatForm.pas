unit _366_CoatForm;

{$mode objfpc}{$H+}

{

  Window for demo 366 - one roll of electrode foil, and five ways to decide to
  stop the line.

  Left card: the roll as a band - thirty lanes across, twelve hundred metres
  along - coloured by the deviation from target.  The die clog shows up as a
  wedge warming from metre 400, the slurry change as a stripe between 820 and
  980, and the bolt as one thin lane that stays hot long after everything else
  has come back.

  Right card: what each of the five rules would have done on this roll - how many
  metres of warning, how many stops it called for nothing, and the bill.  The
  best rule is green; the bar is the warning, so the eye sees immediately that a
  longer extrapolation is not the same as a better one.

  Ported from S:\Industry_Demo\_366_Coat\_366_CoatForm.pas (VCL).  The widget set
  is LCL, so:

  * the two paint boxes keep their Align = alClient and take the inner margins
    the VCL dfm expressed as `Padding` on the parent panel: LCL panels have no
    Padding, aligned children honour BorderSpacing instead, and 12/12/6/12 plus
    6/12/12/12 reproduces the 646x660 and 678x660 client areas of the dfm.
  * `TEncoding.UTF8` / `TStringList.SaveToFile(name, enc)` are replaced by the
    shared DemoWriteCsv, which writes the same utf-8 with a BOM beside the exe.
  * `GetDC` + `BitBlt` + `TPngImage` / `TJPEGImage` are replaced by CaptureForm.
    The source sets SavePreview = SaveWindow, so the preview is the whole window
    and it stays that way.
  * the one-decimal figures go through Dec1, because FPC's `%.1f` rounds a value
    just below a half upward where dcc32 rounds it down (demo 365's 3.6 vs 3.7).

  Everything else - the four numbers on top, the band geometry, the white dashed
  crossing marker, the L1/L30 labels, the four closing sentences under the band,
  the five bars with their labels and the three sentences under them - is the
  source layout.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _366_CoatScene;

type
  TCoatForm = class(TForm)
    pnlTop: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblBrand: TLabel;
    lblBrand2: TLabel;
    pnlKpi: TPanel;
    k1: TLabel;
    k1v: TLabel;
    k2: TLabel;
    k2v: TLabel;
    k3: TLabel;
    k3v: TLabel;
    k4: TLabel;
    k4v: TLabel;
    pnlBottom: TPanel;
    lblHint: TLabel;
    btnExport: TButton;
    btnAbout: TButton;
    pnlLeft: TPanel;
    pbLeft: TPaintBox;
    pnlRight: TPanel;
    pbRight: TPaintBox;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure pbLeftPaint(Sender: TObject);
    procedure pbRightPaint(Sender: TObject);
    procedure btnExportClick(Sender: TObject);
    procedure btnAboutClick(Sender: TObject);
  private
    FScene: TCoatScene;
    FFatal: string;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    procedure UpdateKpi;
  public
    procedure ForceRender;
    function SavePreview(const AFile: string): Boolean;
    function SaveWindow(const AFile: string): Boolean;
    function FaultCount: Integer;
    function ReportText: string;
  end;

var
  CoatForm366: TCoatForm;

implementation

{$R *.lfm}

const
  ColBg = $00231A0E;
  ColCard = $00261D12;
  ColEdge = $004A3A22;
  ColInk = $00F0F4F8;
  ColDim = $009C8B75;
  ColFaint = $006B5F4E;
  ColOk = $0060C060;
  ColBad = $005050E0;
  ColRoute: array [1 .. 5] of TColor =
    ($0060A0F0, $0050D0A0, $0070C0FF, $00D0A040, $00A070F0);

{ ---------------------------------------------------------------- lifecycle }

{ One decimal, rounded the way dcc32 rounds.  FPC's own `%.1f` turns a value
  just under a half upward (36.5 formed from 3.64999999999999991 prints 3.7),
  so the derived figures on the cards go through this instead. }
function Dec1(const V: Double): string;
var
  T: Int64;
begin
  T := Round(V * 10);
  if T < 0 then
    Result := '-' + IntToStr((-T) div 10) + '.' + IntToStr((-T) mod 10)
  else
    Result := IntToStr(T div 10) + '.' + IntToStr(T mod 10);
end;

procedure TCoatForm.FormCreate(Sender: TObject);
begin
  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('366 electrode coating, five stop rules over one 1200 m roll');

  Color := ColBg;
  pnlTop.Color := $0018110A;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $0018110A;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TCoatScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
  FReady := True;
  UpdateKpi;
end;

procedure TCoatForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TCoatForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

{ ------------------------------------------------------------------- text }

procedure TCoatForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TCoatForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S);
  AC.Brush.Style := bsSolid;
end;

procedure TCoatForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 18, AR.Top + 14, ATitle, ColInk, 15, True);
  if ASub <> '' then
    TextAt(AC, AR.Left + 18, AR.Top + 44, ASub, ColDim, 10, False);
end;

{ Deviation to colour: hot lanes go red, thin lanes go blue, and the band
  between 0.4 and 1.0 stays dim on purpose - it is not yet a decision. }
function ColourOf(const ADelta: Double): TColor;
begin
  if ADelta > 1.5 then Result := $004040E8
  else if ADelta > 1.0 then Result := $004080E0
  else if ADelta > 0.4 then Result := $00406080
  else if ADelta < -1.5 then Result := $00E08040
  else if ADelta < -1.0 then Result := $00C06030
  else Result := $00261D12;
end;

{ ------------------------------------------------------------------ left }

procedure TCoatForm.DrawLeft(const AC: TCanvas);
var
  W, H, L, P, X, Y, Block, LaneH, XCross: Integer;
  Plot: TRect;
  V: Double;
  C: TColor;
  S: string;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  PaintCard(AC, Rect(0, 0, W, H), '整卷的偏差带：三十条通道，一千二百米',
    '红＝厚了超过公差，橙＝快到了，蓝＝薄了；那条细红线是一颗螺栓');

  Plot := Rect(56, 84, W - 20, H - 96);
  AC.Brush.Color := $00130D07;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(Plot);

  LaneH := Max(3, Plot.Height div FScene.LaneCount);
  Block := Max(1, FScene.LengthOf div Max(1, Plot.Width div 2));
  for L := 0 to FScene.LaneCount - 1 do
    for P := 0 to (FScene.LengthOf div Block) - 1 do
      begin
        V := FScene.DevOf(L, P * Block);
        X := Plot.Left + Round((P * Block) / FScene.LengthOf * Plot.Width);
        Y := Plot.Top + L * LaneH;
        C := ColourOf(V);
        AC.Brush.Color := C;
        AC.Pen.Color := C;
        AC.Rectangle(X, Y, X + Max(2, Plot.Width div 300), Y + LaneH - 1);
      end;

  { where the true value crosses the tolerance }
  XCross := Plot.Left + Round(FScene.CrossPos / FScene.LengthOf * Plot.Width);
  AC.Pen.Color := clWhite;
  AC.Pen.Width := 1;
  for Y := Plot.Top to Plot.Bottom - 1 do
    if (Y div 6) mod 2 = 0 then
      begin
        AC.MoveTo(XCross, Y);
        AC.LineTo(XCross, Y + 5);
      end;

  S := Format('白虚线＝第 %d 米，真值越过 ±%s%%：从这一米起，', [FScene.CrossPos, Dec1(FScene.Tol)]);
  TextAt(AC, Plot.Left, H - 76, S, ColDim, 10, False);
  TextAt(AC, Plot.Left, H - 56, '涂出来的每一米都进废料。判据能做的只有一件事——比它早。',
    ColDim, 10, False);
  S := Format('第 %d 条通道从 700 米起一直厚 %s%%：宽度平均看不见它，', [FScene.LaneStreak + 1, Dec1(FScene.DevOf(FScene.LaneStreak, 900) - 1.55)]);
  TextAt(AC, Plot.Left, H - 34, S, ColFaint, 9, False);
  TextAt(AC, Plot.Left, H - 16, '这就是为什么单看平均值的判据永远抓不到拉丝。', ColFaint, 9, False);

  TextAt(AC, 8, Plot.Top - 2, 'L1', ColFaint, 8, False);
  TextAt(AC, 8, Plot.Bottom - 16, 'L30', ColFaint, 8, False);
end;

{ ----------------------------------------------------------------- right }

procedure TCoatForm.DrawRight(const AC: TCanvas);
var
  W, H, I, Y, X0, X1, X, BarW: Integer;
  Plot: TRect;
  MaxLead: Double;
  RT: TCoatRoute;
  Col: TColor;
  S: string;
begin
  W := pbRight.Width;
  H := pbRight.Height;
  PaintCard(AC, Rect(0, 0, W, H), '五条判据在这一卷上的成绩',
    '横条＝提前多少米；右边的数字是误停次数、废料米数和年账单');

  MaxLead := 1;
  for I := 1 to 5 do
    if FScene.RouteOf(I).LeadM > MaxLead then MaxLead := FScene.RouteOf(I).LeadM;
  MaxLead := MaxLead * 1.2;

  Plot := Rect(96, 92, W - 130, 92 + 5 * 54);
  AC.Brush.Color := $00130D07;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(Plot.Left - 8, Plot.Top - 8, Plot.Right, Plot.Bottom + 8);

  for I := 1 to 5 do
    begin
      RT := FScene.RouteOf(I);
      Y := Plot.Top + (I - 1) * 54 + 12;
      if I = FScene.BestRoute then Col := ColOk else Col := ColRoute[I];
      TextAt(AC, 18, Y, RT.Key, Col, 11, True);
      TextAt(AC, 18, Y + 18, RT.Short, ColFaint, 8, False);
      BarW := Round(RT.LeadM / MaxLead * (Plot.Width - 300));
      AC.Brush.Color := Col;
      AC.Pen.Color := Col;
      AC.Rectangle(Plot.Left, Y + 2, Plot.Left + Max(1, BarW), Y + 20);
      TextAt(AC, Plot.Left + Max(1, BarW) + 6, Y + 2,
        Format('%.0f m', [RT.LeadM]), ColInk, 10, False);
      RightAt(AC, W - 24, Y + 2, Format('停 %d 次 · 废 %.0f m · %.0f 万/年',
        [RT.Stops, RT.ScrapM, RT.Bill / 10000]), Col, 10, I = FScene.BestRoute);
    end;

  Y := Plot.Bottom + 34;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(20, Y - 12);
  AC.LineTo(W - 20, Y - 12);

  S := Format('最省的是 %s：提前 %.0f 米，一卷误停 %d 次，一年 %.0f 万。',
    [FScene.RouteOf(FScene.BestRoute).Key, FScene.RouteOf(FScene.BestRoute).LeadM,
     FScene.RouteOf(FScene.BestRoute).FalseStops,
     FScene.RouteOf(FScene.BestRoute).Bill / 10000]);
  TextAt(AC, 20, Y, S, ColInk, 11, True);

  TextAt(AC, 20, Y + 30, Format('从 50 米外推到 100 米，提前量只多了 %.0f 米，',
    [FScene.RouteOf(5).LeadM - FScene.RouteOf(4).LeadM]), ColDim, 10, False);
  TextAt(AC, 20, Y + 52, Format('但停车次数从 %d 次涨到 %d 次——一条带噪声的斜率，推得越远越离谱。',
    [FScene.RouteOf(4).Stops, FScene.RouteOf(5).Stops]), ColDim, 10, False);
  TextAt(AC, 20, Y + 80, '真正省钱的不是更早，是更准：一条稳的曲线，推 50 米就够。', ColFaint, 10, False);
end;

procedure TCoatForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TCoatForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TCoatForm.UpdateKpi;
var
  B: TCoatRoute;
begin
  if FScene = nil then Exit;
  B := FScene.RouteOf(FScene.BestRoute);
  k1v.Caption := B.Key + '  ' + B.Name;
  k2v.Caption := Format('%.0f 米', [B.LeadM]);
  k3v.Caption := Format('%d 次 / 卷', [B.Stops]);
  k4v.Caption := Format('%.0f 万 / 年', [B.Bill / 10000]);
  k1.Caption := '年账单最低的判据';
  k2.Caption := '平均提前多少米发现';
  k3.Caption := '一卷里要停几次';
  k4.Caption := '一年停机加废料';
  lblSub.Caption := Format('%d 条通道 × %d 米，公差 ±%s%%，停一次 3000 元',
    [FScene.LaneCount, FScene.LengthOf, Dec1(FScene.Tol)]);
end;

procedure TCoatForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TCoatForm.FaultCount: Integer;
begin
  if FScene = nil then
    begin
      Result := 1;
      Exit;
    end;
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
end;

function TCoatForm.ReportText: string;
begin
  if FScene = nil then
    begin
      Result := 'FAIL  prepare  ' + FFatal;
      Exit;
    end;
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TCoatForm.SaveWindow(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

function TCoatForm.SavePreview(const AFile: string): Boolean;
begin
  { the source saves the whole window twice here, so the preview keeps that }
  Result := SaveWindow(AFile);
end;

procedure TCoatForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  RT: TCoatRoute;
  Fn: string;
begin
  Fn := DemoOutFile('coat', '.csv');
  L := TStringList.Create;
  try
    L.Add('route,name,lead_m,false_stops,scrap_m,bill_per_year');
    for I := 1 to 5 do
      begin
        RT := FScene.RouteOf(I);
        L.Add(Format('%s,%s,%.1f,%d,%.1f,%.2f',
          [RT.Key, RT.Name, RT.LeadM, RT.FalseStops, RT.ScrapM, RT.Bill]));
      end;
    L.Add('');
    L.Add('lane,lane_bias_percent');
    for I := 0 to FScene.LaneCount - 1 do
      L.Add(Format('%d,%.3f', [I + 1, FScene.LaneOf(I)]));
    DemoWriteCsv(Fn, L);
    ShowMessage('已导出：' + Fn);
  finally
    L.Free;
  end;
end;

procedure TCoatForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '极片涂布：把浆料涂在铜箔上，烘干，压实。面密度（mg/cm2）决定电池容量，' + sLineBreak +
    '所以有公差：这卷按 ±1.5% 算。超了就是废料，一米两百块。' + sLineBreak +
    sLineBreak +
    '一卷一千二百米、三十条通道，β 射线测厚仪沿着宽度来回扫，' + sLineBreak +
    '给的是宽度平均。模头会慢慢堵，面密度从四百米开始往上爬；' + sLineBreak +
    '八百二十米换了浆料批次，台阶式地又厚一截；还有一颗螺栓在第 12 条通道上，' + sLineBreak +
    '拉出一条从头到尾的厚线——宽度平均永远看不见它。' + sLineBreak +
    sLineBreak +
    '五条判据：' + sLineBreak +
    'R1 单点超过 1.5% 就停——不会误停，但一米都不提前。' + sLineBreak +
    'R2 五点滑动均值超过 1.2%——提前一点，代价是反应慢。' + sLineBreak +
    'R3 EWMA（λ=0.12）超过 1.2%——同样的灵敏度，更少的抖动。' + sLineBreak +
    'R4 用最近三十点拟合斜率，外推 50 米，预测值超过 1.5% 就停。' + sLineBreak +
    'R5 同样的斜率，外推 100 米。' + sLineBreak +
    sLineBreak +
    '看右卡：外推越远提前越多，但一条有噪声的斜率推得越远越离谱，' + sLineBreak +
    '停一次 3000 块，只抵得上 15 米废料——所以最优不在最左边，在 50 米那里。');
end;

end.
