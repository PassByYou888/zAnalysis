unit _365_DmaForm;

{

  365 - the window.  Layout in _365_DmaForm.dfm; this unit draws the two cards.

  Left: the 24 hour shape of all thirty districts.  Every line is one district's
  average day; the valley at three in the morning is the leakage floor, and the
  lines that have risen out of the family are the ones with a burst.

  Right: the trade.  A route that alarms quickly also alarms wrongly, so the five
  rules land on a curve from quiet-and-slow to fast-and-noisy, and the bill per
  year says which corner of that curve this utility can afford.

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.Imaging.jpeg, Vcl.Imaging.pngimage,
  _365_DmaScene;

type
  TDmaForm = class(TForm)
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
    FScene: TDmaScene;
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

implementation

const
  ColBg = $00231A0E;
  ColCard = $00261D12;
  ColEdge = $004A3A22;
  ColInk = $00F0F4F8;
  ColDim = $009C8B75;
  ColFaint = $006B5F4E;
  ColOk = $0060C060;
  ColBad = $005050E0;
  ColNight = $003A2A18;
  ColRoute: array [1 .. 5] of TColor =
    ($0060A0F0, $0050D0A0, $0070C0FF, $00D0A040, $00A070F0);

{$R *.dfm}

procedure TDmaForm.FormCreate(Sender: TObject);
begin
  Color := ColBg;
  pnlTop.Color := $0018110A;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $0018110A;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;
  FScene := TDmaScene.Create;
  FScene.Prepare;
  FReady := True;
  UpdateKpi;
end;

procedure TDmaForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TDmaForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

procedure TDmaForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TDmaForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(XRight - AC.TextWidth(S), Y, S); AC.Brush.Style := bsSolid;
end;

procedure TDmaForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 18, AR.Top + 14, ATitle, ColInk, 15, True);
  if ASub <> '' then
    TextAt(AC, AR.Left + 18, AR.Top + 44, ASub, ColDim, 10, False);
end;

{ ------------------------------------------------------------------ left }

procedure TDmaForm.DrawLeft(const AC: TCanvas);
var
  W, H, I, Hour, X0, X1, Y0, Y1, X, Y: Integer;
  Plot: TRect;
  V, YMax: Double;
  C: TColor;
  Ratio: Double;
  Hot: Integer;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  PaintCard(AC, Rect(0, 0, W, H), '三十个小区的日用水形状',
    '夜里三点那条谷几乎全是漏损；从线族里抬起来的，就是爆管');

  Hot := 0;
  for I := 0 to FScene.DmaCount - 1 do
    if FScene.RatioOf(I) > 1.10 then Inc(Hot);

  Plot := Rect(46, 86, W - 24, H - 110);
  AC.Brush.Color := $00130D07;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(Plot);

  YMax := 2.0;
  { the quiet window: two to four in the morning }
  X0 := Plot.Left + Round(2 / 23 * (Plot.Width - 1));
  X1 := Plot.Left + Round(4 / 23 * (Plot.Width - 1));
  AC.Brush.Color := ColNight;
  AC.Pen.Color := ColNight;
  AC.Rectangle(X0, Plot.Top + 1, X1, Plot.Bottom - 1);
  TextAt(AC, X0 + 2, Plot.Top + 4, '2-4 点', ColDim, 9, False);

  AC.Pen.Color := $00342A1A;
  AC.MoveTo(Plot.Left, Plot.Bottom - Round(1.0 / YMax * Plot.Height));
  AC.LineTo(Plot.Right, Plot.Bottom - Round(1.0 / YMax * Plot.Height));
  TextAt(AC, 8, Plot.Bottom - Round(1.0 / YMax * Plot.Height) - 8, '日均 1.0', ColFaint, 8, False);
  for I := 0 to 23 do
    if I mod 6 = 0 then
      begin
        X := Plot.Left + Round(I / 23 * (Plot.Width - 1));
        TextAt(AC, X - 6, Plot.Bottom + 4, IntToStr(I), ColFaint, 8, False);
      end;

  for I := 0 to FScene.DmaCount - 1 do
    begin
      Ratio := FScene.RatioOf(I);
      if Ratio > 1.10 then
        begin
          C := ColBad;
          AC.Pen.Width := 2;
        end
      else
        begin
          C := $00483C2C;
          AC.Pen.Width := 1;
        end;
      AC.Pen.Color := C;
      for Hour := 0 to 23 do
        begin
          V := FScene.ShapeOf(I, Hour);
          X := Plot.Left + Round(Hour / 23 * (Plot.Width - 1));
          Y := Plot.Bottom - Round(Min(V, YMax) / YMax * (Plot.Height - 2)) - 1;
          if Hour = 0 then AC.MoveTo(X, Y) else AC.LineTo(X, Y);
        end;
    end;
  AC.Pen.Width := 1;

  TextAt(AC, 24, H - 84, Format('红线 %d 个小区：这一夜比调试期高出一成以上，',
    [Hot]), ColDim, 10, False);
  TextAt(AC, 24, H - 64, '这就是要派人去看的那几个。黄带里的读数，是判据的本体。', ColDim, 10, False);
  TextAt(AC, 24, H - 40, '夏天浇水也会把谷抬起来——这就是 R4 要先扣掉温度的原因。', ColFaint, 10, False);
end;

{ ----------------------------------------------------------------- right }

procedure TDmaForm.DrawRight(const AC: TCanvas);
var
  W, H, I, X0, X1, Y0, Y1, Y, X: Integer;
  Plot: TRect;
  MaxF, MaxD: Double;
  Hot: Integer;
  RT: TDmaRoute;
  Col: TColor;
  S: string;
begin
  W := pbRight.Width;
  H := pbRight.Height;
  PaintCard(AC, Rect(0, 0, W, H), '快和准不能同时要',
    '横轴＝一年白跑几趟；竖轴＝漏了几天才发现；越靠左下越好');

  Plot := Rect(60, 90, W - 40, H - 250);
  AC.Brush.Color := $00130D07;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(Plot);

  MaxF := 1;
  MaxD := 1;
  for I := 1 to 5 do
    begin
      if FScene.RouteOf(I).FalsePY > MaxF then MaxF := FScene.RouteOf(I).FalsePY;
      if FScene.RouteOf(I).DelayDays > MaxD then MaxD := FScene.RouteOf(I).DelayDays;
    end;
  MaxF := MaxF * 1.15;
  MaxD := MaxD * 1.15;

  AC.Pen.Color := $00342A1A;
  AC.MoveTo(Plot.Left, Plot.Bottom - 1);
  AC.LineTo(Plot.Right, Plot.Bottom - 1);
  AC.MoveTo(Plot.Left, Plot.Top);
  AC.LineTo(Plot.Left, Plot.Bottom);

  TextAt(AC, Plot.Left - 40, Plot.Top - 22, Format('%.0f 天', [MaxD]), ColFaint, 8, False);
  TextAt(AC, Plot.Right - 60, Plot.Bottom + 6, Format('%.0f 次/年', [MaxF]), ColFaint, 8, False);
  TextAt(AC, Plot.Left - 40, Plot.Bottom + 6, '0', ColFaint, 8, False);

  for I := 1 to 5 do
    begin
      RT := FScene.RouteOf(I);
      X := Plot.Left + Round(RT.FalsePY / MaxF * (Plot.Width - 20)) + 6;
      Y := Plot.Bottom - Round(RT.DelayDays / MaxD * (Plot.Height - 20)) - 6;
      if I = FScene.BestRoute then Col := ColOk else Col := ColRoute[I];
      AC.Brush.Color := Col;
      AC.Pen.Color := Col;
      AC.Ellipse(X - 6, Y - 6, X + 7, Y + 7);
      TextAt(AC, X + 10, Y - 8, Format('%s %.1f 天', [RT.Key, RT.DelayDays]), Col, 9, True);
    end;

  TextAt(AC, Plot.Left + 8, Plot.Top + 8, '← 越左＝越安静    越上＝越晚发现 →', ColFaint, 9, False);

  Y := H - 226;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(20, Y);
  AC.LineTo(W - 20, Y);
  Y := Y + 10;
  TextAt(AC, 20, Y, '规则', ColDim, 9, False);
  TextAt(AC, 100, Y, '检出', ColDim, 9, False);
  TextAt(AC, 180, Y, '平均天数', ColDim, 9, False);
  TextAt(AC, 280, Y, '白跑', ColDim, 9, False);
  RightAt(AC, W - 20, Y, '年账单', ColDim, 9, False);

  for I := 1 to 5 do
    begin
      RT := FScene.RouteOf(I);
      Y := Y + 26;
      if I = FScene.BestRoute then Col := ColOk
      else if I = FScene.QuietRoute then Col := $0060C0F0
      else Col := ColInk;
      TextAt(AC, 20, Y, RT.Key + ' ' + RT.Name, Col, 11, I = FScene.BestRoute);
      TextAt(AC, 100, Y, Format('%d/%d', [RT.Detected, FScene.LeakTotal]), Col, 11, False);
      TextAt(AC, 180, Y, Format('%.1f 天', [RT.DelayDays]), Col, 11, False);
      TextAt(AC, 280, Y, Format('%.1f 次', [RT.FalsePY]), Col, 11, False);
      RightAt(AC, W - 20, Y, Format('%.0f 万/年', [RT.Bill / 10000]), Col, 11, True);
    end;

  Y := Y + 34;
  S := Format('最省的是 %s（%.0f 万/年）；最安静的是 %s，但它平均拖 %.1f 天才动身。',
    [FScene.RouteOf(FScene.BestRoute).Key, FScene.RouteOf(FScene.BestRoute).Bill / 10000,
     FScene.RouteOf(FScene.QuietRoute).Key, FScene.RouteOf(FScene.QuietRoute).DelayDays]);
  TextAt(AC, 20, Y, S, ColDim, 10, False);
  TextAt(AC, 20, Y + 22, '漏六七天的水才抵得上一次出车；所以判据真正贵的地方是漏掉的，不是报错的。',
    ColDim, 10, False);
end;

procedure TDmaForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TDmaForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TDmaForm.UpdateKpi;
var
  B, Q: TDmaRoute;
  I, Hot: Integer;
begin
  B := FScene.RouteOf(FScene.BestRoute);
  Q := FScene.RouteOf(FScene.QuietRoute);
  Hot := 0;
  for I := 0 to FScene.DmaCount - 1 do
    if FScene.RatioOf(I) > 1.10 then Inc(Hot);
  k1v.Caption := B.Key + '  ' + B.Name;
  k2v.Caption := Format('%.1f 天', [B.DelayDays]);
  k3v.Caption := Format('%.1f 次 / 年', [Q.FalsePY]);
  k4v.Caption := Format('%.0f 万 / 年', [B.Bill / 10000]);
  k1.Caption := '年账单最低的判定规则';
  k2.Caption := '平均拖了几天才发现';
  k3.Caption := Format('今夜超线的小区（%s 一年白跑 %.1f 次）', [Q.Key, Q.FalsePY]);
  k3v.Caption := Format('%d 个 / %d', [Hot, FScene.DmaCount]);
  k4.Caption := '年账单：漏水 + 白跑';
  lblSub.Caption := Format('%d 个分区计量小区，%d 天夜间最小流量，%d 次真实爆管',
    [FScene.DmaCount, FScene.DayCount, FScene.LeakTotal]);
end;

procedure TDmaForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TDmaForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
end;

function TDmaForm.ReportText: string;
begin
  Result := FScene.Report;
end;

function TDmaForm.SaveWindow(const AFile: string): Boolean;
var
  Bmp: TBitmap;
  DC: HDC;
  Pic: TPicture;
  Jpg: TJPEGImage;
  Png: TPngImage;
begin
  Result := False;
  Bmp := TBitmap.Create;
  Pic := TPicture.Create;
  try
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    DC := GetDC(Handle);
    try
      BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, 0, 0, SRCCOPY);
    finally
      ReleaseDC(Handle, DC);
    end;
    if SameText(ExtractFileExt(AFile), '.jpg') then
      begin
        Jpg := TJPEGImage.Create;
        try
          Jpg.Assign(Bmp);
          Jpg.CompressionQuality := 88;
          Jpg.SaveToFile(AFile);
        finally
          Jpg.Free;
        end;
      end
    else
      begin
        Png := TPngImage.Create;
        try
          Png.Assign(Bmp);
          Png.SaveToFile(AFile);
        finally
          Png.Free;
        end;
      end;
    Pic.Bitmap.Assign(Bmp);
    Result := True;
  finally
    Pic.Free;
    Bmp.Free;
  end;
end;

function TDmaForm.SavePreview(const AFile: string): Boolean;
begin
  Result := SaveWindow(AFile);
end;

procedure TDmaForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I, D: Integer;
  RT: TDmaRoute;
  Dir: string;
begin
  Dir := DemoExeDir;
  ForceDirectories(Dir);
  L := TStringList.Create;
  try
    L.Add('route,name,detected,leaks,mean_delay_days,false_per_year,lost_m3,bill_per_year');
    for I := 1 to 5 do
      begin
        RT := FScene.RouteOf(I);
        L.Add(Format('%s,%s,%d,%d,%.3f,%.2f,%.1f,%.2f',
          [RT.Key, RT.Name, RT.Detected, FScene.LeakTotal, RT.DelayDays,
           RT.FalsePY, RT.LostM3, RT.Bill]));
      end;
    L.Add('');
    L.Add('district,leaks,last_night_over_commissioning');
    for D := 0 to FScene.DmaCount - 1 do
      L.Add(Format('%s,%d,%.3f', [FScene.NameOf(D), FScene.LeakNo(D), FScene.RatioOf(D)]));
    L.SaveToFile(DemoOutFile('dma', '.csv'), TEncoding.UTF8);
    ShowMessage('已导出：' + DemoOutFile('dma', '.csv'));
  finally
    L.Free;
  end;
end;

procedure TDmaForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '供水公司管着 30 个分区计量小区（DMA）。每个小区有总表，' + sLineBreak +
    '夜里两点到四点几乎没人用水，那时候的流量基本就是漏损。' + sLineBreak +
    sLineBreak +
    '谷底一年一年往上爬，说明管网在坏。但"爬"这件事有三种来源：' + sLineBreak +
    '真爆管（会一直在，越漏越多）；新客户接进来（台阶，不会退）；' + sLineBreak +
    '夏天浇花（跟气温走，到秋天自己下来）。' + sLineBreak +
    sLineBreak +
    '五条规则：' + sLineBreak +
    'R1 拿调试期头 30 天做基线，超 15% 就报——最安静，也最迟钝。' + sLineBreak +
    'R2 滚动七天基线，超 10%——跟得上季节，但会被自己拖平。' + sLineBreak +
    'R3 同星期几对比，超 8%——把周规律扣掉。' + sLineBreak +
    'R4 先对气温回归，残差超 3σ——把浇花那部分扣掉。' + sLineBreak +
    'R5 对同一个残差做累计和（k=0.5σ、h=5σ）——对缓慢抬升最敏感。' + sLineBreak +
    sLineBreak +
    '右边那张图是全部答案：越快的规则，白跑的次数越多。' + sLineBreak +
    '而一次白跑只花 450 块，漏一天水也才几十块——' + sLineBreak +
    '所以账单把最优锁在了"慢一点、准很多"那一侧。');
end;

end.
