unit _364_DyeForm;

{$mode objfpc}{$H+}

{

  Window for demo 364 - the dyehouse recipe, five ways to find one.

  Dark room, two cards.  The left card is the colour itself: the a*b* plane,
  two thousand old orders as dots in the colour they actually came out, and the
  five hundred new orders as white crosses.  The right card is the five routes:
  one small histogram of the colour error per route with the re-dye line drawn
  in red, then a table of error, over-rate, dye per batch and the yearly bill.

  Ported from S:\Industry_Demo\_364_Dye\_364_DyeForm.pas (VCL).  The widget set
  is LCL now, so:

  * the two paint boxes keep their Align = alClient but take the inner margins
    the VCL dfm expressed as `Padding` on the parent panel: LCL panels have no
    Padding, aligned children honour BorderSpacing instead, and 12/12/6/12 plus
    6/12/12/12 reproduces the 646x660 and 678x660 client areas of the dfm.
  * `TEncoding.UTF8` / `TStringList.SaveToFile(name, enc)` / `ForceDirectories`
    do not exist here in that shape; the csv goes through DemoWriteCsv, which
    writes the same utf-8 with a BOM into the executable's own directory.
  * `GetDC` + `BitBlt` + `TPngImage` / `TJPEGImage` are replaced by the shared
    CaptureForm helper.  The source sets SavePreview = SaveWindow, so the
    preview really is the whole window, and it stays that way.
  * `FScene.Prepare` runs inside try/except like the rest of the series: a
    broken model must leave a FAIL line in the report, not an unhandled
    exception with no evidence.
  * `ColRoute` stays a typed array constant; assigning it to a TColor variable
    is fine, but an untyped `$00xxxxxx` in an expression would be an Integer.

  Everything else - the four numbers on top, the axes, the dot radius, the
  twelve histogram bins of 0.25 dE, the red rule at dE 2.0, the best row in
  green and the worst in red, the two closing sentences - is the source layout.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _364_DyeScene;

type
  TDyeForm = class(TForm)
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
    FScene: TDyeScene;
    FFatal: string;
    FReady: Boolean;
    procedure PaintCard(const AC: TCanvas; const AR: TRect; const ATitle, ASub: string);
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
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
  DyeForm364: TDyeForm;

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

procedure TDyeForm.FormCreate(Sender: TObject);
begin
  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('364 dyehouse recipe, five routes over 2000 synthetic orders');

  Color := ColBg;
  pnlTop.Color := $0018110A;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $0018110A;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TDyeScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
  FReady := True;
  UpdateKpi;
  lblTitle.Caption := '364  染色车间 - 这张色卡该用哪个配方';
  lblHint.Caption := '点＝老订单的真实颜色；十字＝这次要打的 500 张单；右卡红虚线＝重染线';
end;

procedure TDyeForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TDyeForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

{ ------------------------------------------------------------------- text }

procedure TDyeForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TDyeForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S);
  AC.Brush.Style := bsSolid;
end;

procedure TDyeForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR.Left, AR.Top, AR.Right, AR.Bottom);
  TextAt(AC, AR.Left + 18, AR.Top + 14, ATitle, ColInk, 15, True);
  if ASub <> '' then
    TextAt(AC, AR.Left + 18, AR.Top + 44, ASub, ColDim, 10, False);
end;

{ ------------------------------------------------------------------ left }

procedure TDyeForm.DrawLeft(const AC: TCanvas);
var
  W, H: Integer;
  Plot: TRect;
  I, X, Y, Rad, K: Integer;
  A, B, V, AMin, AMax, BMin, BMax, Pad: Double;
  C: TColor;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  PaintCard(AC, Rect(0, 0, W, H), '颜色就是一个点：a*b* 平面',
    '横轴 a* 红绿，竖轴 b* 黄蓝；点的大小不打紧，位置就是颜色');

  Plot := Rect(28, 78, W - 28, H - 92);
  AC.Brush.Color := $00130D07;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(Plot.Left, Plot.Top, Plot.Right, Plot.Bottom);

  AC.Pen.Color := $00342A1A;
  AC.Pen.Width := 1;
  AC.MoveTo((Plot.Left + Plot.Right) div 2, Plot.Top);
  AC.LineTo((Plot.Left + Plot.Right) div 2, Plot.Bottom);
  AC.MoveTo(Plot.Left, (Plot.Top + Plot.Bottom) div 2);
  AC.LineTo(Plot.Right, (Plot.Top + Plot.Bottom) div 2);
  TextAt(AC, Plot.Right - 20, (Plot.Top + Plot.Bottom) div 2 - 20, '+a', ColFaint, 9, False);
  TextAt(AC, Plot.Left + 4, (Plot.Top + Plot.Bottom) div 2 - 20, '-a', ColFaint, 9, False);
  TextAt(AC, (Plot.Left + Plot.Right) div 2 + 6, Plot.Top + 4, '+b', ColFaint, 9, False);
  TextAt(AC, (Plot.Left + Plot.Right) div 2 + 6, Plot.Bottom - 20, '-b', ColFaint, 9, False);

  AMin := FScene.LabOf(0, 1);
  AMax := AMin;
  BMin := FScene.LabOf(0, 2);
  BMax := BMin;
  for I := 1 to FScene.Count - 1 do
    begin
      A := FScene.LabOf(I, 1);
      B := FScene.LabOf(I, 2);
      if A < AMin then AMin := A;
      if A > AMax then AMax := A;
      if B < BMin then BMin := B;
      if B > BMax then BMax := B;
    end;
  Pad := (AMax - AMin) * 0.08 + 1;
  AMin := AMin - Pad;
  AMax := AMax + Pad;
  Pad := (BMax - BMin) * 0.08 + 1;
  BMin := BMin - Pad;
  BMax := BMax + Pad;
  if AMax - AMin < 4 then AMax := AMin + 4;
  if BMax - BMin < 4 then BMax := BMin + 4;

  { one dot per old order, in the colour that order really came out }
  Rad := 2;
  for I := 0 to FScene.Count - 1 do
    begin
      A := FScene.LabOf(I, 1);
      B := FScene.LabOf(I, 2);
      V := FScene.LabOf(I, 0);
      if V < 0 then V := 0;
      X := Plot.Left + Round((A - AMin) / (AMax - AMin) * (Plot.Width - 1));
      Y := Plot.Bottom - Round((B - BMin) / (BMax - BMin) * (Plot.Height - 1));
      if (X < Plot.Left + 2) or (X > Plot.Right - 3) then Continue;
      if (Y < Plot.Top + 2) or (Y > Plot.Bottom - 3) then Continue;
      C := FScene.LabToRgb(FScene.LabOf(I, 0), A, B);
      AC.Brush.Color := C;
      AC.Pen.Color := C;
      AC.Rectangle(X - Rad, Y - Rad, X + Rad + 1, Y + Rad + 1);
    end;

  { the five hundred new orders, as crosses }
  for K := 0 to FScene.TestCount - 1 do
    begin
      I := FScene.TestIdx(K);
      A := FScene.LabOf(I, 1);
      B := FScene.LabOf(I, 2);
      X := Plot.Left + Round((A - AMin) / (AMax - AMin) * (Plot.Width - 1));
      Y := Plot.Bottom - Round((B - BMin) / (BMax - BMin) * (Plot.Height - 1));
      if (X < Plot.Left + 3) or (X > Plot.Right - 4) then Continue;
      if (Y < Plot.Top + 3) or (Y > Plot.Bottom - 4) then Continue;
      AC.Pen.Color := clWhite;
      AC.Pen.Width := 1;
      AC.MoveTo(X - 3, Y);
      AC.LineTo(X + 4, Y);
      AC.MoveTo(X, Y - 3);
      AC.LineTo(X, Y + 4);
    end;

  TextAt(AC, 28, H - 74, '同一个 a*b* 坐标，在棉上和涤纶上是两个颜色：', ColDim, 10, False);
  TextAt(AC, 28, H - 54, '布吃染料的量差 3% 到 7%，一吨布就差出一条重染线。', ColDim, 10, False);
end;

{ ----------------------------------------------------------------- right }

procedure TDyeForm.DrawRight(const AC: TCanvas);
var
  W, H: Integer;
  BandY, BandH, I, K, Bin, BinW, X0, X1, Y: Integer;
  Bins: array [0 .. 11] of Integer;
  MaxBin: Integer;
  DE, T: Double;
  RT: TDyeRoute;
  XTol: Integer;
  Col: TColor;
begin
  W := pbRight.Width;
  H := pbRight.Height;
  PaintCard(AC, Rect(0, 0, W, H), '五条路线，五百张新单，一条重染线',
    '每条一根色差分布：横轴 0 到 3，红虚线外就是要重染的那部分');

  BandH := 34;
  X0 := 92;
  X1 := W - 150;
  XTol := X0 + Round(2.0 / 3.0 * (X1 - X0));
  for I := 1 to 5 do
    begin
      BandY := 78 + (I - 1) * (BandH + 8);
      RT := FScene.RouteOf(I);
      Col := ColRoute[I];
      TextAt(AC, 20, BandY + 8, RT.Key, ColInk, 11, True);
      TextAt(AC, 20, BandY + 24, RT.Short, ColFaint, 8, False);
      AC.Brush.Color := $00130D07;
      AC.Pen.Color := ColEdge;
      AC.Rectangle(X0, BandY, X1, BandY + BandH);

      { twelve bins of 0.25 dE, straight up from the floor }
      for Bin := 0 to 11 do Bins[Bin] := 0;
      for K := 0 to FScene.TestCount - 1 do
        begin
          DE := FScene.DEOf(I, K);
          Bin := Trunc(DE / 0.25);
          if Bin < 0 then Bin := 0;
          if Bin > 11 then Bin := 11;
          Inc(Bins[Bin]);
        end;
      MaxBin := 1;
      for Bin := 0 to 11 do if Bins[Bin] > MaxBin then MaxBin := Bins[Bin];
      BinW := (X1 - X0) div 12;
      for Bin := 0 to 11 do
        begin
          if Bins[Bin] = 0 then Continue;
          T := Bins[Bin] / MaxBin;
          Y := BandY + BandH - Round(T * (BandH - 4));
          AC.Brush.Color := Col;
          AC.Pen.Color := Col;
          AC.Rectangle(X0 + Bin * BinW + 1, Y, X0 + (Bin + 1) * BinW - 1,
            BandY + BandH);
        end;
      AC.Pen.Color := ColBad;
      AC.Pen.Width := 1;
      AC.MoveTo(XTol, BandY);
      AC.LineTo(XTol, BandY + BandH);
      RightAt(AC, W - 20, BandY + 4, Format('dE %.2f', [RT.MeanDE]), ColInk, 11, True);
      RightAt(AC, W - 20, BandY + 20, Format('重染 %.0f%%', [RT.OverRate * 100]),
        ColDim, 9, False);
    end;

  Y := 78 + 5 * (BandH + 8) + 10;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(20, Y);
  AC.LineTo(W - 20, Y);

  Y := Y + 10;
  TextAt(AC, 20, Y, '路线', ColDim, 9, False);
  TextAt(AC, 150, Y, '色差', ColDim, 9, False);
  TextAt(AC, 240, Y, '重染率', ColDim, 9, False);
  TextAt(AC, 330, Y, '染料/批', ColDim, 9, False);
  RightAt(AC, W - 20, Y, '年账单', ColDim, 9, False);

  { the table: green is the cheapest route, red the dearest, and the label
    marks the best accuracy separately - they are not the same thing here }
  for I := 1 to 5 do
    begin
      RT := FScene.RouteOf(I);
      Y := Y + 26;
      if I = FScene.BestRoute then Col := ColOk
      else if I = FScene.WorstRoute then Col := ColBad
      else Col := ColInk;
      if I = FScene.BestDE then
        TextAt(AC, 20, Y, RT.Key + ' 最优精度', Col, 11, True)
      else
        TextAt(AC, 20, Y, RT.Key + ' ' + RT.Name, Col, 11, I = FScene.BestRoute);
      TextAt(AC, 150, Y, Format('%.2f', [RT.MeanDE]), Col, 11, False);
      TextAt(AC, 240, Y, Format('%.0f%%', [RT.OverRate * 100]), Col, 11, False);
      TextAt(AC, 330, Y, Format('%.0f 元', [RT.DyeCost]), Col, 11, False);
      RightAt(AC, W - 20, Y, Format('%.0f 万/年', [RT.Bill / 10000]), Col, 11, True);
    end;

  Y := Y + 34;
  TextAt(AC, 20, Y, Format('最省的 %s 和最贵的 %s 一年差 %.0f 万：',
    [FScene.RouteOf(FScene.BestRoute).Key, FScene.RouteOf(FScene.WorstRoute).Key,
     (FScene.RouteOf(FScene.WorstRoute).Bill - FScene.RouteOf(FScene.BestRoute).Bill) / 10000]),
    ColDim, 10, False);
  TextAt(AC, 20, Y + 22, Format('差的不在染料钱，在那 %.0f%% 要重染的布上。',
    [FScene.RouteOf(FScene.WorstRoute).OverRate * 100]), ColDim, 10, False);
end;

procedure TDyeForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TDyeForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TDyeForm.UpdateKpi;
var
  B: TDyeRoute;
begin
  if FScene = nil then Exit;
  B := FScene.RouteOf(FScene.BestRoute);
  k1v.Caption := B.Key + '  ' + B.Name;
  k2v.Caption := Format('%.2f', [FScene.RouteOf(FScene.BestDE).MeanDE]);
  k3v.Caption := Format('%.0f%%', [FScene.RouteOf(FScene.WorstRoute).OverRate * 100]);
  k4v.Caption := Format('%.0f 元 / 吨', [B.DyeCost / 2]);
  k2.Caption := Format('平均色差（%s 最低）', [FScene.RouteOf(FScene.BestDE).Key]);
  k3.Caption := Format('要重染的比例（%s 最高）', [FScene.RouteOf(FScene.WorstRoute).Key]);
  lblSub.Caption := Format('%d 张老订单，%d 张新单，%d 种布，三个染料；重染线 dE=2.0',
    [FScene.Count, FScene.TestCount, 4]);
end;

procedure TDyeForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TDyeForm.FaultCount: Integer;
begin
  if FScene = nil then
    begin
      Result := 1;
      Exit;
    end;
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
end;

function TDyeForm.ReportText: string;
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

function TDyeForm.SaveWindow(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

function TDyeForm.SavePreview(const AFile: string): Boolean;
begin
  { the source saves the whole window twice here, so the preview keeps that }
  Result := SaveWindow(AFile);
end;

procedure TDyeForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I, K, D: Integer;
  RT: TDyeRoute;
  Fn: string;
begin
  Fn := DemoOutFile('dye', '.csv');
  L := TStringList.Create;
  try
    L.Add('route,name,mean_de,over_rate,dye_cost_per_batch,bill_per_year');
    for I := 1 to 5 do
      begin
        RT := FScene.RouteOf(I);
        L.Add(Format('%s,%s,%.4f,%.4f,%.2f,%.2f',
          [RT.Key, RT.Name, RT.MeanDE, RT.OverRate, RT.DyeCost, RT.Bill]));
      end;
    L.Add('');
    L.Add('best_route_predicted_recipes');
    L.Add('test_index,fabric,dye1_pct,dye2_pct,dye3_pct');
    for K := 0 to 19 do
      begin
        D := FScene.TestIdx(K);
        L.Add(Format('%d,%s,%.3f,%.3f,%.3f', [D, FScene.FabName(FScene.FabOf(D)),
          FScene.PredConc(FScene.BestRoute, K, 0), FScene.PredConc(FScene.BestRoute, K, 1),
          FScene.PredConc(FScene.BestRoute, K, 2)]));
      end;
    DemoWriteCsv(Fn, L);
    ShowMessage('已导出：' + Fn);
  finally
    L.Free;
  end;
end;

procedure TDyeForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '染色车间每天做的事：客户拿一张色卡来，你要在三个染料上给出一个配方。' + sLineBreak +
    '配方浓了，布太深，要剥色重染；淡了，也要重染。一缸两吨布，重染三千六。' + sLineBreak +
    sLineBreak +
    '这台机器里有 2000 张老订单：每张记着三个染料的用量，和它最后真的染出来的颜色。' + sLineBreak +
    '布种有四种，每种吃染料的量都不一样——棉吃满，涤纶少 7%，混纺少 4%。' + sLineBreak +
    '这个差别没有人写进配方本，它只在老订单的颜色里。' + sLineBreak +
    sLineBreak +
    '五条路线：' + sLineBreak +
    'R1 找颜色最近的那张老单，照抄配方。' + sLineBreak +
    'R2 只在同一种布的老单里找最近的。' + sLineBreak +
    'R3 同一种布里找五张最近的，按距离加权平均。' + sLineBreak +
    'R4 用一个整体的回归，从颜色直接算出三个染料。' + sLineBreak +
    'R5 每种布各回归一次——四个小模型，各自知道自己那种布的吃色。' + sLineBreak +
    sLineBreak +
    '看右卡：精度最好的是 R5，账单最低的也是 R5，但两者不是同一件事——' + sLineBreak +
    '真正拉开钱的是重染率，不是染料用量。');
end;

end.
