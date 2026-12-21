unit _369_ShelfForm;

{$mode objfpc}{$H+}
{$codepage utf8}

{

  369 - the window.  Layout in _369_ShelfForm.lfm; this unit draws the two cards.

  Left: the shelf seen from the aisle, four rows by ten facings.  Colour is how
  many minutes that facing stood empty across the month - the eye-level row is
  amber all the way along, the bottom bulk row is almost black.  The five worst
  facings are framed in white, because those are the five worth a fixed camera.

  Right: each detector as one stacked bar - the money lost to seeing the gap
  late, the money lost to never seeing it, and the money spent walking to
  shelves that were full all along.

  Ported from S:\Industry_Demo\_369_Shelf\_369_ShelfForm.pas (VCL).  What the
  widget set forced:

  * the two paint boxes keep their Align = alClient and take the inner margins
    the VCL dfm wrote as `Padding`: LCL panels have no Padding, aligned children
    honour BorderSpacing instead, and 12/12/6/12 land 6/12/12/12 reproduce the
    646x660 and 678x660 client areas of the dfm.
  * `RGB(r, g, b)` is not exported by LCL's Graphics; the heat ramp calls
    RGBToColor with the same three integers, so every facing keeps its colour.
  * the source's local `Min` (minutes on this facing) shadows Math.Min, which is
    the name of a function here as well; it is renamed `OmMin` and nothing else
    changes.
  * `GetDC` + `BitBlt` + `TPngImage` / `TJPEGImage` are replaced by CaptureForm,
    and the source sets SavePreview = SaveWindow, so the preview is the window.
  * `ForceDirectories` and `TStringList.SaveToFile(name, TEncoding.UTF8)` are
    replaced by the shared DemoWriteCsv, which writes the same utf-8 with a BOM
    beside the executable.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _369_ShelfScene;

type
  TShelfForm = class(TForm)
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
    FScene: TShelfScene;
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
    procedure LayoutKpi;
    function HeatColour(const AMinutes: Integer): TColor;
  public
    procedure ForceRender;
    function SavePreview(const AFile: string): Boolean;
    function SaveWindow(const AFile: string): Boolean;
    function FaultCount: Integer;
    function ReportText: string;
  end;

var
  ShelfForm369: TShelfForm;

implementation

{$R *.lfm}

const
  ColBg = $00120F0C;
  ColCard = $001A1712;
  ColEdge = $003A3428;
  ColInk = $00F4F0E8;
  ColDim = $00A79E8C;
  ColFaint = $006E6656;
  ColOk = $0070C080;
  ColBad = $005050E0;
  ColRoute: array [1 .. 5] of TColor =
    ($0060A0F0, $0050D0A0, $00E0B050, $00D07040, $00B070F0);

{ ---------------------------------------------------------------- lifecycle }

procedure TShelfForm.FormCreate(Sender: TObject);
begin
  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('369 forty facings, five shelf detectors, thirty days');

  Color := ColBg;
  pnlTop.Color := $000D0B08;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000D0B08;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TShelfScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
  FReady := True;
  UpdateKpi;
end;

procedure TShelfForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TShelfForm.FormResize(Sender: TObject);
begin
  LayoutKpi;
  if not FReady then Exit;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

{ The four KPI blocks are laid out on a 26 + n * (width div 4) grid.  At the
  design width of 1360 this reproduces the .lfm coordinates (26 / 366 / 706 /
  1046) exactly, and it keeps the right-most block inside the client area once
  the window is dragged narrower - a fixed Left leaves the last KPI value cut
  in half by the right edge at 1180 pixels wide. }
procedure TShelfForm.LayoutKpi;
var
  W, Step, I: Integer;
  Box: array [0 .. 3] of TLabel;
  Val: array [0 .. 3] of TLabel;
begin
  if pnlKpi = nil then Exit;
  W := pnlKpi.ClientWidth;
  if W <= 0 then Exit;
  Step := W div 4;
  Box[0] := k1;  Box[1] := k2;  Box[2] := k3;  Box[3] := k4;
  Val[0] := k1v; Val[1] := k2v; Val[2] := k3v; Val[3] := k4v;
  for I := 0 to 3 do
  begin
    if Box[I] <> nil then Box[I].Left := 26 + I * Step;
    if Val[I] <> nil then Val[I].Left := 26 + I * Step;
  end;
end;

{ ------------------------------------------------------------------- text }

procedure TShelfForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TShelfForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S);
  AC.Brush.Style := bsSolid;
end;

procedure TShelfForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 18, AR.Top + 14, ATitle, ColInk, 15, True);
  if ASub <> '' then
    TextAt(AC, AR.Left + 18, AR.Top + 44, ASub, ColDim, 10, False);
end;

function TShelfForm.HeatColour(const AMinutes: Integer): TColor;
var
  T: Double;
begin
  T := AMinutes / 1500.0;
  if T > 1 then T := 1;
  if T < 0 then T := 0;
  if T < 0.34 then
    Result := RGBToColor(Round(26 + 30 * T / 0.34), Round(24 + 40 * T / 0.34),
      Round(20 + 12 * T / 0.34))
  else if T < 0.68 then
    Result := RGBToColor(Round(56 + 150 * (T - 0.34) / 0.34),
      Round(64 + 60 * (T - 0.34) / 0.34), Round(32 - 6 * (T - 0.34) / 0.34))
  else
    Result := RGBToColor(Round(206 + 40 * (T - 0.68) / 0.32),
      Round(124 - 60 * (T - 0.68) / 0.32), Round(26 + 14 * (T - 0.68) / 0.32));
end;

{ ------------------------------------------------------------------ left }

procedure TShelfForm.DrawLeft(const AC: TCanvas);
var
  W, H, R, C, X, Y, CW, CH, Idx, OmMin, I, Worst, Share: Integer;
  Plot: TRect;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  PaintCard(AC, Rect(0, 0, W, H), '货架正面：四层十格，颜色是这个月空了多久',
    '一格＝一个面位；白框＝最该装摄像头盯住的五格');

  Plot := Rect(84, 96, W - 24, H - 128);
  AC.Brush.Color := $000B0906;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(Plot);

  { the source computes this share of the month sitting in the five worst
    facings and then never prints it; dcc32 flagged it as H2077 and it is kept
    here so the file still reads like the source }
  Worst := 0;
  for I := 0 to FScene.FacingCount - 1 do
    if FScene.IsWorst(I) then Worst := Worst + FScene.OosMinutesOf(I);
  Share := Round(Worst * 100 / Max(1, FScene.TotalMinutes));

  CW := (Plot.Width - 8) div FScene.Cols;
  CH := (Plot.Height - 8) div FScene.Rows;

  for R := 0 to FScene.Rows - 1 do
    for C := 0 to FScene.Cols - 1 do
      begin
        Idx := R * FScene.Cols + C;
        OmMin := FScene.OosMinutesOf(Idx);
        X := Plot.Left + 4 + C * CW;
        Y := Plot.Top + 4 + R * CH;
        AC.Brush.Color := HeatColour(OmMin);
        AC.Pen.Color := ColEdge;
        AC.Rectangle(X + 2, Y + 2, X + CW - 4, Y + CH - 6);

        TextAt(AC, X + 7, Y + 6, Format('%d-%d', [FScene.Rows - R, C + 1]),
          ColFaint, 8, False);
        TextAt(AC, X + 7, Y + CH - 28, Format('%d 次', [FScene.OosCountOf(Idx)]),
          ColDim, 8, False);
        TextAt(AC, X + 6, Y + CH - 54, Format('%d分', [OmMin]), ColInk, 9, True);

        if FScene.IsWorst(Idx) then
          begin
            AC.Pen.Color := clWhite;
            AC.Pen.Width := 2;
            AC.Brush.Style := bsClear;
            AC.Rectangle(X + 2, Y + 2, X + CW - 4, Y + CH - 6);
            AC.Brush.Style := bsSolid;
            AC.Pen.Width := 1;
          end;
      end;

  for R := 0 to FScene.Rows - 1 do
    begin
      Y := Plot.Top + 4 + R * CH;
      if R = 0 then TextAt(AC, 10, Y + CH div 2 - 8, '顶层', ColDim, 9, False)
      else if R = 1 then TextAt(AC, 10, Y + CH div 2 - 8, '视线层', ColInk, 9, True)
      else if R = 2 then TextAt(AC, 10, Y + CH div 2 - 8, '中层', ColDim, 9, False)
      else TextAt(AC, 10, Y + CH div 2 - 8, '底层', ColDim, 9, False);
    end;

  TextAt(AC, Plot.Left, H - 104,
    Format('一个月 %d 次空架、合计 %d 分钟，全都按 1.2 元/分钟算。',
    [FScene.EventCount, FScene.TotalMinutes]), ColDim, 10, False);
  TextAt(AC, Plot.Left, H - 80, '视线层空得最快，底层几乎不动——所以不是"每个货架都要摄像头"，',
    ColDim, 10, False);
  TextAt(AC, Plot.Left, H - 56, '是"这五格值得装"：白框五格就是钱该花的地方。', ColFaint, 10, False);
end;

{ ----------------------------------------------------------------- right }

procedure TShelfForm.DrawRight(const AC: TCanvas);
var
  W, H, R, Y, BarX, BarMax, WLate, WMiss, WFalse, Total: Integer;
  F: ShRule;
  MaxBill: Double;
  Col: TColor;
begin
  W := pbRight.Width;
  H := pbRight.Height;
  PaintCard(AC, Rect(0, 0, W, H), '五个检测器，一条账：晚、漏、白跑',
    '橙色＝发现得晚，红色＝根本没发现，蓝色＝把满架当成空架的白跑');

  MaxBill := 1;
  for R := 1 to 5 do
    if FScene.RuleOf(R).Bill > MaxBill then MaxBill := FScene.RuleOf(R).Bill;
  MaxBill := MaxBill * 1.08;

  BarX := 18;
  BarMax := W - 40;

  for R := 1 to 5 do
    begin
      F := FScene.RuleOf(R);
      Y := 96 + (R - 1) * 68;
      Col := ColRoute[R];
      if R = FScene.BestRoute then Col := ColOk;

      TextAt(AC, 18, Y, F.Key, Col, 11, True);
      TextAt(AC, 46, Y, F.Name, ColInk, 10, True);
      TextAt(AC, 46, Y + 17, Format('检出 %.0f%% · 晚 %d 分 · 误报 %.1f 次/天',
        [F.DetProb * 100, F.DelayMin, F.FalsePerDay]), ColFaint, 8, False);

      Total := Round((F.LostLate + F.LostMiss + F.FalseCost) / (MaxBill / 12) * BarMax);
      WLate := 0; WMiss := 0; WFalse := 0;
      if (F.LostLate + F.LostMiss + F.FalseCost) > 0 then
        begin
          WLate := Round(F.LostLate / (F.LostLate + F.LostMiss + F.FalseCost) * Total);
          WMiss := Round(F.LostMiss / (F.LostLate + F.LostMiss + F.FalseCost) * Total);
          WFalse := Total - WLate - WMiss;
        end;

      AC.Pen.Color := ColCard;
      AC.Brush.Color := $00E0A050;
      AC.Rectangle(BarX, Y + 44, BarX + Max(1, WLate), Y + 52);
      AC.Brush.Color := $005050D8;
      AC.Rectangle(BarX + WLate, Y + 44, BarX + WLate + Max(1, WMiss), Y + 52);
      AC.Brush.Color := $00C08040;
      AC.Rectangle(BarX + WLate + WMiss, Y + 44,
        BarX + WLate + WMiss + Max(1, WFalse), Y + 52);

      RightAt(AC, W - 20, Y, Format('%.0f 万/年', [F.Bill / 10000]), Col, 10,
        R = FScene.BestRoute);
      RightAt(AC, W - 20, Y + 17, Format('晚 %.1f · 漏 %.1f · 白跑 %.1f 万',
        [F.LostLate * 12 / 10000, F.LostMiss * 12 / 10000, F.FalseCost * 12 / 10000]),
        ColFaint, 8, False);
    end;

  Y := 96 + 5 * 68 - 6;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(18, Y - 8);
  AC.LineTo(W - 18, Y - 8);

  F := FScene.RuleOf(FScene.BestRoute);
  TextAt(AC, 18, Y, Format('最省的是 %s %s：一年 %.0f 万。',
    [F.Key, F.Name, F.Bill / 10000]), ColInk, 11, True);
  TextAt(AC, 18, Y + 26, Format('R1 什么都看得见（%d 次），代价是每天 %.0f 次白跑：',
    [FScene.RuleOf(1).Caught, FScene.RuleOf(1).FalsePerDay]), ColDim, 10, False);
  TextAt(AC, 18, Y + 48, Format('白跑一年 %.0f 万，比它漏掉的 %.0f 万还多。',
    [FScene.RuleOf(1).FalseCost * 12 / 10000, FScene.RuleOf(1).LostMiss * 12 / 10000]),
    ColDim, 10, False);
  TextAt(AC, 18, Y + 76, '把朝向也算进去，促销牌就不会再被当成空架——省下来的全是白跑的钱。',
    ColFaint, 10, False);
end;

procedure TShelfForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TShelfForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TShelfForm.UpdateKpi;
var
  F: ShRule;
begin
  if FScene = nil then Exit;
  F := FScene.RuleOf(FScene.BestRoute);
  k1v.Caption := F.Key + '  ' + F.Name;
  k2v.Caption := Format('%.0f %%', [F.DetProb * 100]);
  k3v.Caption := Format('%.1f 次 / 天', [F.FalsePerDay]);
  k4v.Caption := Format('%.0f 万 / 年', [F.Bill / 10000]);
  k1.Caption := '年账单最低的检测器';
  k2.Caption := '缺货能抓到多少';
  k3.Caption := '每天白跑几趟';
  k4.Caption := '一年晚到加白跑';
  lblSub.Caption := Format('%d 个面位 · %d 天 · 每分钟一帧 · 1.2 元/分钟',
    [FScene.FacingCount, 30]);
end;

procedure TShelfForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TShelfForm.FaultCount: Integer;
begin
  if FScene = nil then
    begin
      Result := 1;
      Exit;
    end;
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
end;

function TShelfForm.ReportText: string;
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

function TShelfForm.SaveWindow(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

function TShelfForm.SavePreview(const AFile: string): Boolean;
begin
  { the source saves the whole window twice here, so the preview keeps that }
  Result := SaveWindow(AFile);
end;

procedure TShelfForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I, R: Integer;
  F: ShRule;
  Fn: string;
begin
  Fn := DemoOutFile('shelf', '.csv');
  L := TStringList.Create;
  try
    L.Add('rule,name,detect_rate,delay_min,false_per_day,caught,missed,false_alarms,bill_per_year');
    for R := 1 to 5 do
      begin
        F := FScene.RuleOf(R);
        L.Add(Format('%s,%s,%.2f,%d,%.1f,%d,%d,%d,%.2f',
          [F.Key, F.Name, F.DetProb, F.DelayMin, F.FalsePerDay, F.Caught,
           F.Missed, F.FalseAlarms, F.Bill]));
      end;
    L.Add('');
    L.Add('facing,row,col,empty_events,empty_minutes');
    for I := 0 to FScene.FacingCount - 1 do
      L.Add(Format('%d,%d,%d,%d,%d',
        [I + 1, I div FScene.Cols + 1, I mod FScene.Cols + 1,
         FScene.OosCountOf(I), FScene.OosMinutesOf(I)]));
    DemoWriteCsv(Fn, L);
    ShowMessage('已导出：' + Fn);
  finally
    L.Free;
  end;
end;

procedure TShelfForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '货架缺货：顾客拿走最后一瓶，货架就空了，一直到有人推着车路过才补上。' + sLineBreak +
    '摄像头看得见这个空档，但"看见"只是一半，另一半是"什么时候告诉谁"。' + sLineBreak +
    sLineBreak +
    '四十个面位（四层十格），三十天，每分钟一帧。视线层空得最勤，' + sLineBreak +
    '底层是大包装，几乎不动；一次空架 35 到 175 分钟，一个月两百多次。' + sLineBreak +
    sLineBreak +
    '五个检测器：' + sLineBreak +
    'R1 单帧深度阈值：低于阈值就算空，什么都看得见，一天白跑六趟。' + sLineBreak +
    'R2 帧间差分：跟上一帧比，动过才算，阴影也会动。' + sLineBreak +
    'R3 空位模板：跟存好的空货架图比，促销牌长得像空位。' + sLineBreak +
    'R4 模板加朝向：把排面角度也算进去，促销牌就不像了。' + sLineBreak +
    'R5 连续五帧确认：五帧都说空才叫人，稳，但晚八分钟。' + sLineBreak +
    sLineBreak +
    '账：一个面位空一分钟丢 1.2 元毛利；从叫人到补满 20 分钟；' + sLineBreak +
    '一次白跑（店员走到满架前，来回五分钟）25 元。月份乘十二。');
end;

end.
