unit _375_PotholeForm;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  375 - the window.  Layout in _375_PotholeForm.lfm; this unit paints the two cards.

  Left: the street.  Thirty hundred-metre segments as one ribbon, coloured by
  the PCI the segment has today, with the potholes that are already open drawn
  as dots on top.  Under the ribbon the same thirty segments again, this time as
  two lines: where they started, and where the winning rule leaves them after
  five years.

  Right: the five rules, one bar each, the bar being five years of money.

  Ported from S:\Industry_Demo\_375_Pothole\_375_PotholeForm.pas (VCL).  What
  the widget set forced:

  * `Padding` on the side panels became `BorderSpacing` on the aligned paint
    boxes.
  * `RGB(R, G, B)` became `RGBToColor`.
  * `GetDC` + `BitBlt` + `TPngImage` / `TJPEGImage` became `CaptureForm`; the
    source sets SavePreview = SaveWindow, so preview and ui are one picture.
  * `TStringList.SaveToFile(name, TEncoding.UTF8)` became DemoWriteCsv.
  * every `Format` whose open array sat on a continuation line is built into a
    local `S` first (FPC reports (3026) otherwise) - the text is unchanged.
  * LayoutKpi is the source's own routine, kept verbatim.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _375_PotholeScene;

type
  TPotholeForm = class(TForm)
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
    FScene: TPotholeScene;
    FReady: Boolean;
    procedure TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
      const AColor: TColor; ASize: Integer; ABold: Boolean);
    procedure PaintCard(const AC: TCanvas; const AR: TRect;
      const ATitle, ASub: string);
    procedure DrawLeft(const AC: TCanvas);
    procedure DrawRight(const AC: TCanvas);
    function PciColor(APci: Double): TColor;
    procedure LayoutKpi;
    procedure UpdateKpi;
  public
    procedure Boot;
    procedure ForceRender;
    function SavePreview(const AFile: string): Boolean;
    function SaveWindow(const AFile: string): Boolean;
    function FaultCount: Integer;
    function ReportText: string;
  end;

var
  PotholeForm375: TPotholeForm;

implementation

const
  ColBg = $00100E0B;
  ColCard = $001A1612;
  ColEdge = $003A3128;
  ColInk = $00E8F0F4;
  ColDim = $00A8B4BE;
  ColFaint = $00807A70;
  ColWarn = $004B8CF0;
  ColOk = $0078C08A;
  ColCool = $00D1A05C;

  RouteCol: array [1 .. 5] of TColor =
    (ColCool, $00C08AC0, $0060B0A8, $0080A0D8, ColOk);

{$R *.lfm}

{ ------------------------------------------------------------------ small }

procedure TPotholeForm.TextAt(const AC: TCanvas; X, Y: Integer;
  const S: string; const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  { TextOut paints its background with the current brush; after a filled cell
    that brush is the cell colour, so every label turns into a chip. }
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then
    AC.Font.Style := [fsBold]
  else
    AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TPotholeForm.RightAt(const AC: TCanvas; XRight, Y: Integer;
  const S: string; const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then
    AC.Font.Style := [fsBold]
  else
    AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S); AC.Brush.Style := bsSolid;
end;

procedure TPotholeForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 20, AR.Top + 16, ATitle, ColInk, 12, True);
  TextAt(AC, AR.Left + 20, AR.Top + 42, ASub, ColFaint, 9, False);
end;

function TPotholeForm.PciColor(APci: Double): TColor;
var
  T: Double;
  R, G, B: Integer;
begin
  { 100 = sound green, 40 = amber, 20 = red.  Linear in two legs so the
    dangerous half of the range is not squeezed into three shades. }
  if APci > 70 then
    T := (100 - APci) / 30          { 0 at 100, 1 at 70 }
  else
    T := 1 + (70 - APci) / 50;      { 1 at 70, 2 at 20 }
  if T < 0 then T := 0;
  if T > 2 then T := 2;
  if T <= 1 then
    begin
      R := Round(120 + 135 * T);
      G := Round(192 - 40 * T);
      B := Round(120 - 60 * T);
    end
  else
    begin
      R := 255;
      G := Round(152 - 100 * (T - 1));
      B := Round(60 - 30 * (T - 1));
    end;
  Result := RGBToColor(R, G, B);
end;

{ ------------------------------------------------------------------ left }

procedure TPotholeForm.DrawLeft(const AC: TCanvas);
var
  W, H, I, X, Y, SW, Gap, RbY, RbH, ChY, ChH, Dots, D, Px, Py: Integer;
  Pci, MaxPci: Double;
  Col: TColor;
  S: string;
begin
  W := pbLeft.ClientWidth;
  H := pbLeft.ClientHeight;
  PaintCard(AC, Rect(0, 0, W, H), '三公里路切成三十段：颜色 = 今天还剩多少 PCI',
    '带上的点 = 已经破开的坑槽；30 个 100 米段，五年、五种花法');

  { ---- ribbon ---- }
  RbY := 96;
  RbH := 56;
  Gap := 2;
  SW := (W - 44 - (Segments - 1) * Gap) div Segments;
  for I := 0 to Segments - 1 do
    begin
      X := 22 + I * (SW + Gap);
      Col := PciColor(FScene.StartPci(I));
      AC.Brush.Color := Col;
      AC.Pen.Color := ColCard;
      AC.Pen.Width := 1;
      AC.Rectangle(X, RbY, X + SW, RbY + RbH);

      { open potholes today, one dot per step down the scale, capped at five }
      Dots := 0;
      if FScene.StartPci(I) < 45 then Dots := 5
      else if FScene.StartPci(I) < 55 then Dots := 3
      else if FScene.StartPci(I) < 62 then Dots := 1;
      for D := 0 to Dots - 1 do
        begin
          AC.Brush.Color := $00202020;
          AC.Pen.Color := $00202020;
          AC.Ellipse(X + 3 + D * 5, RbY + RbH - 12, X + 6 + D * 5, RbY + RbH - 9);
        end;
    end;

  { white outline over the five worst segments today }
  for I := 0 to 4 do
    begin
      D := FScene.WorstIndex(I);
      X := 22 + D * (SW + Gap);
      AC.Brush.Style := bsClear;
      AC.Pen.Color := ColInk;
      AC.Pen.Width := 2;
      AC.Rectangle(X, RbY, X + SW, RbY + RbH);
      AC.Pen.Width := 1;
    end;

  { kilometre ruler }
  for I := 0 to Segments do
    if (I mod 5) = 0 then
      begin
        X := 22 + I * (SW + Gap) - Gap div 2;
        AC.Pen.Color := ColEdge;
        AC.MoveTo(X, RbY + RbH + 2);
        AC.LineTo(X, RbY + RbH + 6);
        S := Format('%dm', [I * 100]);
        TextAt(AC, X - 8, RbY + RbH + 8, S, ColFaint, 7, False);
      end;

  { ---- PCI chart ---- }
  ChY := RbY + RbH + 34;
  ChH := H - ChY - 96;
  if ChH < 80 then ChH := 80;

  { gridlines at 40 / 60 / 80 }
  for I := 0 to 2 do
    begin
      Pci := 40 + I * 20;
      Y := ChY + ChH - Round(Pci / 100 * ChH);
      AC.Pen.Color := ColEdge;
      AC.MoveTo(40, Y);
      AC.LineTo(W - 22, Y);
      S := Format('%.0f', [Pci]);
      TextAt(AC, 12, Y - 7, S, ColFaint, 7, False);
    end;

  { today, as a dashed line }
  AC.Pen.Color := $00606060;
  AC.Pen.Style := psDot;
  for I := 0 to Segments - 1 do
    begin
      Pci := FScene.StartPci(I);
      Px := 40 + Round(I / (Segments - 1) * (W - 62));
      Py := ChY + ChH - Round(Pci / 100 * ChH);
      if I = 0 then AC.MoveTo(Px, Py) else AC.LineTo(Px, Py);
    end;

  { after five years under the winning rule, as a solid line }
  AC.Pen.Style := psSolid;
  AC.Pen.Color := ColOk;
  AC.Pen.Width := 2;
  MaxPci := 0;
  for I := 0 to Segments - 1 do
    begin
      Pci := FScene.FinalPci(I);
      if Pci > MaxPci then MaxPci := Pci;
      Px := 40 + Round(I / (Segments - 1) * (W - 62));
      Py := ChY + ChH - Round(Pci / 100 * ChH);
      if I = 0 then AC.MoveTo(Px, Py) else AC.LineTo(Px, Py);
    end;
  AC.Pen.Width := 1;

  { No inline label on the green line: it sat on top of the dashed one.  The
    two lines are named in the caption under the chart instead. }

  S := Format('虚点 = 今天，绿线 = %s 跑完五年；横轴每格 100 米，纵轴是 PCI。',
    [FScene.Method(FScene.BestMethod).Key]);
  TextAt(AC, 22, H - 62, S, ColDim, 9, False);
  TextAt(AC, 22, H - 36, '中段那五格是"坏掉的一公里"，白框就是先要动的地方。',
    ColFaint, 9, False);
  { MaxPci is computed by the source and never printed either; it stays because
    the points are drawn in a loop that also tracks it, and dropping the
    tracking would mean editing the loop for no reason }
end;

{ ----------------------------------------------------------------- right }

procedure TPotholeForm.DrawRight(const AC: TCanvas);
var
  W, H, I, Y, Pitch, BarX, BarMax, BarLen, BarH, BarDy, FootDy, FootPt: Integer;
  MaxCost: Double;
  M: TMethodInfo;
  Col: TColor;
  Compact: Boolean;
  S: string;
begin
  W := pbRight.ClientWidth;
  H := pbRight.ClientHeight;
  PaintCard(AC, Rect(0, 0, W, H), '五种花钱法：同一条路、同一笔预算、同一个五年',
    '条长 = 五年总花费，右边是五年后平均 PCI 和还剩几段低于 40');

  MaxCost := 1;
  for I := 1 to 5 do
    if FScene.Method(I).Cost > MaxCost then
      MaxCost := FScene.Method(I).Cost;

  Pitch := (H - 92 - 128) div 5;
  if Pitch > 92 then Pitch := 92;
  if Pitch < 44 then Pitch := 44;
  Compact := Pitch < 60;
  BarH := 8;
  BarDy := 22;
  FootDy := 36;
  FootPt := 8;
  if Compact then
    begin
      BarH := 6;
      BarDy := 20;
      FootDy := 30;
      FootPt := 7;
    end;

  for I := 1 to 5 do
    begin
      M := FScene.Method(I);
      Y := 92 + (I - 1) * Pitch;
      Col := RouteCol[I];
      if I = FScene.BestMethod then Col := ColOk;

      TextAt(AC, 18, Y, M.Key, Col, 11, True);
      TextAt(AC, 46, Y, M.Name, ColInk, 10, True);
      S := Format('%.1f 万', [M.Cost / 10000]);
      RightAt(AC, W - 20, Y, S, Col, 10, I = FScene.BestMethod);

      BarX := 46;
      BarMax := W - 20 - 96 - BarX;
      BarLen := Round(M.Cost / MaxCost * BarMax);
      AC.Pen.Color := ColCard;
      AC.Brush.Color := Col;
      AC.Rectangle(BarX, Y + BarDy, BarX + Max(3, BarLen), Y + BarDy + BarH);
      AC.Brush.Style := bsClear;

      S := Format('末年均 PCI %.1f · 差段 %d 段 · 累计补坑 %.0f m2',
        [M.PciEnd, M.BadSeg, M.PatchM2]);
      TextAt(AC, BarX, Y + FootDy, S, ColFaint, FootPt, False);
      if not Compact then
        TextAt(AC, BarX, Y + 50, M.Note, ColDim, 8, False);
    end;

  Y := 92 + 5 * Pitch + 4;
  if Y > H - 118 then Y := H - 118;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y);
  AC.LineTo(W - 18, Y);

  M := FScene.Method(FScene.BestMethod);
  S := Format('五年后最好：%s %s，均 PCI %.1f、花 %.1f 万。',
    [M.Key, M.Name, M.PciEnd, M.Cost / 10000]);
  TextAt(AC, 18, Y + 8, S, ColInk, 11, True);
  S := Format('坏了才补便宜 %d 万，但末年均 PCI 只有 %.1f、差段 %d 段。',
    [Round((FScene.Method(2).Cost - FScene.Method(1).Cost) / 10000),
     FScene.Method(1).PciEnd, FScene.Method(1).BadSeg]);
  TextAt(AC, 18, Y + 34, S, ColDim, 9, False);
  if H - (Y + 56) > 16 then
    TextAt(AC, 18, Y + 56, 'PCI 越低掉得越快——省下的第一笔，五年后连本带利还回来。', ColFaint, 9, False);
end;

{ ------------------------------------------------------------------ form }

procedure TPotholeForm.FormCreate(Sender: TObject);
begin
  Boot;
end;

procedure TPotholeForm.LayoutKpi;
var
  I, ColW: Integer;
  L: array [0 .. 3] of TLabel;
  V: array [0 .. 3] of TLabel;
begin
  L[0] := k1; L[1] := k2; L[2] := k3; L[3] := k4;
  V[0] := k1v; V[1] := k2v; V[2] := k3v; V[3] := k4v;
  ColW := (ClientWidth - 52) div 4;
  for I := 0 to 3 do
    begin
      L[I].Left := 26 + I * ColW;
      L[I].Width := ColW - 12;
      V[I].Left := 26 + I * ColW;
      V[I].Width := ColW - 12;
    end;
end;

procedure TPotholeForm.Boot;
begin
  if FScene <> nil then Exit;
  Color := ColBg;
  pnlTop.Color := $000D0B08;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000D0B08;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TPotholeScene.Create;
  FScene.Prepare;
  FReady := True;
  LayoutKpi;
  UpdateKpi;
end;

procedure TPotholeForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TPotholeForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  LayoutKpi;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TPotholeForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TPotholeForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TPotholeForm.UpdateKpi;
var
  M, M1: TMethodInfo;
  S: string;
begin
  M := FScene.Method(FScene.BestMethod);
  M1 := FScene.Method(1);
  k1.Caption := '五年后路况最好的一种';
  k1v.Caption := M.Key + '  ' + M.Name;
  k2.Caption := '它五年后平均 PCI';
  S := Format('%.1f', [M.PciEnd]);
  k2v.Caption := S;
  k3.Caption := '它还剩下几段低于 40';
  S := Format('%d 段', [M.BadSeg]);
  k3v.Caption := S;
  k4.Caption := '比"坏了才补"多花多少';
  S := Format('%.1f 万', [(M.Cost - M1.Cost) / 10000]);
  k4v.Caption := S;
  S := Format('30 段 x 100 米 = 3 公里 · %d 年 · 五种养护花钱法', [Years]);
  lblSub.Caption := S;
end;

procedure TPotholeForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TPotholeForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
end;

function TPotholeForm.ReportText: string;
begin
  Result := FScene.SelfTest;
end;

function TPotholeForm.SaveWindow(const AFile: string): Boolean;
begin
  { the source grabbed the window DC with BitBlt, which returns a black bitmap
    for an LCL window; CaptureForm paints the widget set's own tree }
  Result := CaptureForm(Self, AFile);
end;

function TPotholeForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

procedure TPotholeForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  M: TMethodInfo;
  S: string;
begin
  L := TStringList.Create;
  try
    L.Add('rule,name,note,cost,pci_end,bad_seg,patch_m2');
    for I := 1 to 5 do
      begin
        M := FScene.Method(I);
        S := Format('%s,%s,%s,%.0f,%.1f,%d,%.0f',
          [M.Key, M.Name, M.Note, M.Cost, M.PciEnd, M.BadSeg, M.PatchM2]);
        L.Add(S);
      end;
    L.Add('');
    L.Add('segment,start_pci,final_pci,final_pothole_m2');
    for I := 0 to Segments - 1 do
      begin
        S := Format('%d,%.1f,%.1f,%d',
          [I + 1, FScene.StartPci(I), FScene.FinalPci(I), FScene.FinalPothole(I)]);
        L.Add(S);
      end;
    DemoWriteCsv(DemoOutFile('pothole', '.csv'), L);
    EvidenceNote('export pothole rows=' + IntToStr(L.Count));
    ShowMessage('已导出：' + DemoOutFile('pothole', '.csv'));
  finally
    L.Free;
  end;
end;

procedure TPotholeForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '三公里城市道路切成三十个 100 米段，每段一个 PCI（路面状况指数）。' + sLineBreak +
    '每年每段都会掉：掉的速度跟当前 PCI 有关——PCI 越低掉得越快，' + sLineBreak +
    '所以"等坏了再修"省的是眼前的小钱，赔的是后面的大修。' + sLineBreak +
    sLineBreak +
    '单价：坑槽冷补 180 元/m2、热补 260 元/m2、灌缝 22 元/米、微表处 4200 元/段、罩面 12000 元/段。' + sLineBreak +
    sLineBreak +
    '五种花法：' + sLineBreak +
    'R1 坏了才补：只冷补坑槽，裂缝不管。' + sLineBreak +
    'R2 三年一罩：每三年全线微表处，中间只补坑。' + sLineBreak +
    'R3 预算排序：每年 30 万，全给最差的路段（低于 45 罩面、低于 70 微表处）。' + sLineBreak +
    'R4 先封裂：PCI 低于 70 先灌缝，坑槽用热补。' + sLineBreak +
    'R5 三年大修：第三年把最差十段一次罩面，其余只补坑。' + sLineBreak +
    sLineBreak +
    '左图：上面一条是今天三十段的 PCI（白框是当前最差五段），下面折线是今天与五年后。');
end;

end.
