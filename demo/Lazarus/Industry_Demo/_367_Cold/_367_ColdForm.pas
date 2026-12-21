unit _367_ColdForm;

{$mode objfpc}{$H+}

{

  Window for demo 367 - eight medicine cabinets, ninety days, and the question a
  pharmacist actually asks: can this batch go out?

  Left card: the cabinets as eight rows, ninety days across, coloured by the
  day's hottest reading blended with the day's mean.  A four minute door opening
  is one pale tick, a defrost cycle a wide faint smear, an outage a dark red
  column; the white dots mark the stretches whose heat load really did spoil the
  batch, which is a small subset of everything that went over eight degrees.

  Right card: the mean kinetic temperature of each cabinet on one ruler from two
  to twelve degrees - all eight inside the green band, which is exactly the
  argument - and under it what each of the five rules would have done.

  Ported from S:\Industry_Demo\_367_Cold\_367_ColdForm.pas (VCL).  The widget set
  is LCL, so:

  * the two paint boxes keep their Align = alClient and take the inner margins
    the VCL dfm expressed as `Padding` on the parent panel: LCL panels have no
    Padding, aligned children honour BorderSpacing instead, and 12/12/6/12 plus
    6/12/12/12 reproduces the 646x660 and 678x660 client areas of the dfm.
  * `TEncoding.UTF8` / `TStringList.SaveToFile(name, enc)` / `ForceDirectories`
    are replaced by the shared DemoWriteCsv, which writes the same utf-8 with a
    BOM beside the executable.
  * `GetDC` + `BitBlt` + `TPngImage` / `TJPEGImage` are replaced by CaptureForm.
    The source sets SavePreview = SaveWindow, so the preview is the whole window.
  * `FScene.Prepare` runs inside try/except like the rest of the series: a broken
    model must leave a FAIL line in the report, not an unhandled exception with
    no evidence.

  Everything else - the row and day grid, the blend of the day's peak with the
  day's mean at 0.55/0.45, the white dots under harmful episodes, the day ticks
  every ten days, the ruler with its band, the eight staggered dots, the five
  bars and the three closing sentences - is the source layout.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _367_ColdScene;

type
  TColdForm = class(TForm)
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
    FScene: TColdScene;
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
  ColdForm367: TColdForm;

implementation

{$R *.lfm}

const
  ColBg = $00140F0B;
  ColCard = $001C1610;
  ColEdge = $003A3226;
  ColInk = $00F2F0EA;
  ColDim = $00A0937F;
  ColFaint = $006B6154;
  ColOk = $0070C080;
  ColBad = $005050E0;
  ColRoute: array [1 .. 5] of TColor =
    ($0060A0F0, $0050D0A0, $00E0B050, $00D07040, $00B070F0);

{ ---------------------------------------------------------------- lifecycle }

{ One decimal, rounded the way dcc32 rounds.  FPC's own `%.1f` turns a value
  just under a half upward (3.64999999999999991 prints as 3.7 where dcc32 prints
  3.6), so derived figures on the cards go through this instead. }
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

procedure TColdForm.FormCreate(Sender: TObject);
begin
  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('367 cold chain, five release rules over 90 days of 8 cabinets');

  Color := ColBg;
  pnlTop.Color := $000F0B07;
  pnlKpi.Color := ColBg;
  pnlBottom.Color := $000F0B07;
  pnlLeft.Color := ColBg;
  pnlRight.Color := ColBg;

  FScene := TColdScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
  FReady := True;
  UpdateKpi;
end;

procedure TColdForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TColdForm.FormResize(Sender: TObject);
begin
  if not FReady then Exit;
  if pbLeft <> nil then pbLeft.Invalidate;
  if pbRight <> nil then pbRight.Invalidate;
end;

{ ------------------------------------------------------------------- text }

procedure TColdForm.TextAt(const AC: TCanvas; X, Y: Integer; const S: string;
  const AColor: TColor; ASize: Integer; ABold: Boolean);
begin
  AC.Brush.Style := bsClear;
  AC.Font.Name := 'Microsoft YaHei UI';
  AC.Font.Size := ASize;
  AC.Font.Color := AColor;
  if ABold then AC.Font.Style := [fsBold] else AC.Font.Style := [];
  AC.Brush.Style := bsClear; AC.TextOut(X, Y, S); AC.Brush.Style := bsSolid;
end;

procedure TColdForm.RightAt(const AC: TCanvas; XRight, Y: Integer; const S: string;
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

procedure TColdForm.PaintCard(const AC: TCanvas; const AR: TRect;
  const ATitle, ASub: string);
begin
  AC.Brush.Color := ColCard;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(AR);
  TextAt(AC, AR.Left + 18, AR.Top + 14, ATitle, ColInk, 15, True);
  if ASub <> '' then
    TextAt(AC, AR.Left + 18, AR.Top + 44, ASub, ColDim, 10, False);
end;

{ a temperature, as a colour: cold is a quiet teal, warm is amber, breach is red }
function HeatOf(const ATemp: Double): TColor;
begin
  if ATemp > 11.0 then Result := $003030D8
  else if ATemp > 9.0 then Result := $004848C8
  else if ATemp > 8.0 then Result := $004040A8
  else if ATemp > 7.0 then Result := $00186078
  else if ATemp > 5.8 then Result := $00144A44
  else if ATemp > 4.4 then Result := $00123228
  else Result := $000E241C;
end;

{ ------------------------------------------------------------------ left }

procedure TColdForm.DrawLeft(const AC: TCanvas);
var
  W, H, C, D, K, X, Y, RowH, DayW, I, MaxIdx: Integer;
  Plot: TRect;
  T, Hi: Double;
  S: string;
begin
  W := pbLeft.Width;
  H := pbLeft.Height;
  PaintCard(AC, Rect(0, 0, W, H), '八个柜子，九十天：每个格子里最热的那一个点',
    '青＝安全，琥珀＝擦着 8 ℃ 走，红＝真的超了；红点下面那个白点是产品已经熟了');

  Plot := Rect(64, 92, W - 22, H - 104);
  AC.Brush.Color := $000B0806;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(Plot);

  RowH := Max(6, Plot.Height div FScene.CabCount);
  DayW := Max(2, Plot.Width div FScene.DayCount);

  for C := 0 to FScene.CabCount - 1 do
    begin
      for D := 0 to FScene.DayCount - 1 do
        begin
          Hi := -99;
          for K := 0 to FScene.PerDay - 1 do
            begin
              T := FScene.TempOf(C, D * FScene.PerDay + K);
              if T > Hi then Hi := T;
            end;
          { and the day's average, blended in, so a wide defrost is visible }
          T := 0;
          for K := 0 to FScene.PerDay - 1 do
            T := T + FScene.TempOf(C, D * FScene.PerDay + K);
          T := (T / FScene.PerDay) * 0.45 + Hi * 0.55;
          X := Plot.Left + Round(D * Plot.Width / FScene.DayCount);
          Y := Plot.Top + C * RowH;
          AC.Brush.Color := HeatOf(T);
          AC.Pen.Color := AC.Brush.Color;
          AC.Rectangle(X, Y, X + Max(2, DayW - 1), Y + RowH - 2);
        end;

      { a white dot under every stretch that actually spoiled the batch }
      for I := 0 to FScene.EpiCountOf(C) - 1 do
        if FScene.EpiHarmOf(C, I) then
          begin
            MaxIdx := FScene.EpiStartOf(C, I) div FScene.PerDay;
            X := Plot.Left + Round(MaxIdx * Plot.Width / FScene.DayCount);
            Y := Plot.Top + C * RowH + RowH - 2;
            AC.Brush.Color := clWhite;
            AC.Pen.Color := clWhite;
            AC.Rectangle(X, Y + 1, X + 3, Y + 3);
          end;

      TextAt(AC, 8, Plot.Top + C * RowH + RowH div 2 - 9,
        Format('柜%d', [C + 1]), ColDim, 9, False);
    end;

  { day ticks every ten days }
  for D := 0 to 8 do
    begin
      X := Plot.Left + Round(D * 10 * Plot.Width / FScene.DayCount);
      TextAt(AC, X - 6, Plot.Bottom + 6, IntToStr(D * 10), ColFaint, 8, False);
    end;
  TextAt(AC, Plot.Right - 30, Plot.Bottom + 6, '天', ColFaint, 8, False);

  S := Format('%d 段超过 8 ℃，其中 %d 段的热负荷真的把药煮坏了。',
    [FScene.EpisodeTotal, FScene.HarmTotal]);
  TextAt(AC, Plot.Left, H - 74, S, ColDim, 10, False);
  TextAt(AC, Plot.Left, H - 52, '开门四分钟、化霜四十分钟、凌晨停电——温度图上三样都一样红，',
    ColDim, 10, False);
  TextAt(AC, Plot.Left, H - 30, '但药吸收的热量差几十倍。整柜报废一次三万五，放行错了十二万。',
    ColFaint, 10, False);
end;

{ ----------------------------------------------------------------- right }

procedure TColdForm.DrawRight(const AC: TCanvas);
var
  W, H, I, C, Y, X0, X1, X, BarW: Integer;
  BaseY, DotY: Integer;
  RT: TColdRule;
  Col: TColor;
  M: Double;
  MaxBill: Double;
  S: string;
begin
  W := pbRight.Width;
  H := pbRight.Height;
  PaintCard(AC, Rect(0, 0, W, H), 'MKT 落在尺上的哪里，五条判定各抓了几批',
    '绿带是 2-8 ℃；一个点＝一个柜子九十天的均动力学温度');

  { the ruler }
  X0 := 44;
  X1 := W - 30;
  BaseY := 108;
  AC.Brush.Color := $000B0806;
  AC.Pen.Color := ColEdge;
  AC.Rectangle(X0 - 6, BaseY - 46, X1 + 6, BaseY + 30);

  { the allowed band, two to eight }
  AC.Brush.Color := $00143024;
  AC.Pen.Color := ColEdge;
  X := X0 + Round((2 - 2) / 10 * (X1 - X0));
  AC.Rectangle(X, BaseY - 10, X0 + Round((8 - 2) / 10 * (X1 - X0)), BaseY + 10);
  AC.Pen.Color := ColOk;
  AC.Pen.Width := 2;
  AC.MoveTo(X0, BaseY);
  AC.LineTo(X1, BaseY);
  AC.Pen.Width := 1;

  for I := 2 to 12 do
    begin
      X := X0 + Round((I - 2) / 10 * (X1 - X0));
      AC.Pen.Color := ColFaint;
      AC.MoveTo(X, BaseY - 6);
      AC.LineTo(X, BaseY + 6);
      TextAt(AC, X - 5, BaseY + 10, IntToStr(I), ColFaint, 8, False);
    end;
  TextAt(AC, X1 - 46, BaseY - 32, '℃ 均动力学', ColFaint, 8, False);

  { one dot per cabinet, staggered over three tracks so they do not stack up }
  for C := 0 to FScene.CabCount - 1 do
    begin
      M := FScene.MktOf(C);
      if M < 2 then M := 2;
      if M > 12 then M := 12;
      X := X0 + Round((M - 2) / 10 * (X1 - X0));
      DotY := BaseY - 8 - (C mod 4) * 12;
      if M > 8 then Col := $004848C8 else Col := $0060C080;
      AC.Brush.Color := Col;
      AC.Pen.Color := Col;
      AC.Ellipse(X - 4, DotY - 4, X + 4, DotY + 4);
      if (C mod 2) = 0 then
        RightAt(AC, X - 7, DotY - 7, IntToStr(C + 1), ColFaint, 8, False)
      else
        TextAt(AC, X + 7, DotY - 7, IntToStr(C + 1), ColFaint, 8, False);
    end;

  { the five rules }
  MaxBill := 1;
  for I := 1 to 5 do
    if FScene.RuleOf(I).Bill > MaxBill then MaxBill := FScene.RuleOf(I).Bill;
  MaxBill := MaxBill * 1.1;

  Y := BaseY + 52;
  TextAt(AC, 18, Y - 24, '五条判定在这九十天里的账', ColDim, 10, True);
  for I := 1 to 5 do
    begin
      RT := FScene.RuleOf(I);
      if I = FScene.BestRoute then Col := ColOk else Col := ColRoute[I];
      TextAt(AC, 18, Y + (I - 1) * 40, RT.Key, Col, 11, True);
      TextAt(AC, 46, Y + (I - 1) * 40, RT.Name, ColInk, 10, False);
      TextAt(AC, 46, Y + (I - 1) * 40 + 17, RT.Short, ColFaint, 8, False);
      BarW := Round(RT.Bill / MaxBill * (W - 500));
      AC.Brush.Color := Col;
      AC.Pen.Color := Col;
      AC.Rectangle(196, Y + (I - 1) * 40 + 4, 196 + Max(2, BarW), Y + (I - 1) * 40 + 16);
      RightAt(AC, W - 20, Y + (I - 1) * 40, Format('%.0f 万/年', [RT.Bill / 10000]),
        Col, 10, I = FScene.BestRoute);
      RightAt(AC, W - 20, Y + (I - 1) * 40 + 17,
        Format('废%d 冤%d 漏%d 拦%d',
        [RT.Scraps, RT.FalseScrap, RT.Missed, RT.Intercepts]), ColFaint, 8, False);
    end;

  Y := Y + 5 * 40 + 18;
  AC.Pen.Color := ColEdge;
  AC.MoveTo(20, Y - 10);
  AC.LineTo(W - 20, Y - 10);

  RT := FScene.RuleOf(FScene.BestRoute);
  S := Format('最省的是 %s：%s，一年 %.0f 万。', [RT.Key, RT.Name, RT.Bill / 10000]);
  TextAt(AC, 20, Y, S, ColInk, 11, True);
  S := Format('R1 见红就判废：%d 批里有 %d 批其实没坏——三万五一批，',
    [FScene.RuleOf(1).Scraps, FScene.RuleOf(1).FalseScrap]);
  TextAt(AC, 20, Y + 26, S, ColDim, 10, False);
  S := Format('一年白扔 %.0f 万。可它一次也没漏，所以没人敢改。',
    [FScene.RuleOf(1).FalseScrap * 35000 * 365 / 90 / 10000]);
  TextAt(AC, 20, Y + 48, S, ColDim, 10, False);
  TextAt(AC, 20, Y + 76, 'MKT 那八个点全在绿带里：九十天折成一个数，什么也看不见——这才是它没用武之地。',
    ColFaint, 10, False);
end;

procedure TColdForm.pbLeftPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawLeft(pbLeft.Canvas);
end;

procedure TColdForm.pbRightPaint(Sender: TObject);
begin
  if not FReady then Exit;
  DrawRight(pbRight.Canvas);
end;

procedure TColdForm.UpdateKpi;
var
  B: TColdRule;
begin
  if FScene = nil then Exit;
  B := FScene.RuleOf(FScene.BestRoute);
  k1v.Caption := B.Key + '  ' + B.Name;
  k2v.Caption := Format('%d 批 / 90 天', [B.Scraps]);
  k3v.Caption := Format('%d 批', [B.Missed]);
  k4v.Caption := Format('%.0f 万 / 年', [B.Bill / 10000]);
  k1.Caption := '年账单最低的判定';
  k2.Caption := '要判废几批';
  k3.Caption := '漏放几批';
  k4.Caption := '一年判废加召回';
  lblSub.Caption := Format('%d 个柜 × %d 天 × 每 %d 分钟，2-8 ℃，判废 35000 元',
    [FScene.CabCount, FScene.DayCount, 30]);
end;

procedure TColdForm.ForceRender;
begin
  UpdateKpi;
  if pbLeft <> nil then pbLeft.Repaint;
  if pbRight <> nil then pbRight.Repaint;
  Update;
end;

function TColdForm.FaultCount: Integer;
begin
  if FScene = nil then
    begin
      Result := 1;
      Exit;
    end;
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
end;

function TColdForm.ReportText: string;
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

function TColdForm.SaveWindow(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

function TColdForm.SavePreview(const AFile: string): Boolean;
begin
  { the source saves the whole window twice here, so the preview keeps that }
  Result := SaveWindow(AFile);
end;

procedure TColdForm.btnExportClick(Sender: TObject);
var
  L: TStringList;
  I, C: Integer;
  RT: TColdRule;
  Fn: string;
begin
  Fn := DemoOutFile('cold', '.csv');
  L := TStringList.Create;
  try
    L.Add('rule,name,scraps,false_scrap,missed,intercepts,bill_per_year');
    for I := 1 to 5 do
      begin
        RT := FScene.RuleOf(I);
        L.Add(Format('%s,%s,%d,%d,%d,%d,%.2f',
          [RT.Key, RT.Name, RT.Scraps, RT.FalseScrap, RT.Missed, RT.Intercepts, RT.Bill]));
      end;
    L.Add('');
    L.Add('cabinet,mkt_degrees,hottest_degrees');
    for C := 0 to FScene.CabCount - 1 do
      L.Add(Format('%d,%.2f,%.2f', [C + 1, FScene.MktOf(C),
        FScene.TempOf(C, 0)]));
    DemoWriteCsv(Fn, L);
    ShowMessage('已导出：' + Fn);
  finally
    L.Free;
  end;
end;

procedure TColdForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '冷链药品：疫苗、胰岛素、血液制品，必须在 2-8 ℃ 里待着。' + sLineBreak +
    '超了就是"偏离"，偏离要不要整柜报废，看的是药吸了多少热，不是读数多难看。' + sLineBreak +
    sLineBreak +
    '八个柜、九十天、每半小时一个点。事件有四种：' + sLineBreak +
    '开门（几分钟，尖，热负荷小）、化霜（半小时到一小时，很缓，热负荷中）、' + sLineBreak +
    '凌晨停电（十几分钟就冲到十五度，热负荷大）、探头漂移（慢慢偏，看不见）。' + sLineBreak +
    sLineBreak +
    '五条判定：' + sLineBreak +
    'R1 任一点超过 8 ℃ 就整柜报废——最安全，也最浪费。' + sLineBreak +
    'R2 连续三十分钟超限才报——放过短尖峰，放不过长缓升。' + sLineBreak +
    'R3 峰值超过 10 ℃ 就报——深度跳变抓得到，缓慢的偏移抓不到。' + sLineBreak +
    'R4 累积热负荷（等效 25 ℃ 分钟数）超过阈值——真正对应药品降解。' + sLineBreak +
    'R5 看升温斜率，预测三十分钟内要破 8 ℃ 就先转移——抢在破线之前。' + sLineBreak +
    sLineBreak +
    '账：判废一批 35000 元，加上调查 800 元；放行错了召回 120000 元。' + sLineBreak +
    '看左卡：红格子里真正该报废的只有少数，白点标出来的那些才是。' + sLineBreak +
    '右卡那把 MKT 尺是反例：八个柜子全落在 2-8 的绿带里，' + sLineBreak +
    '因为它把九十天折成了一个平均数——而药是被那半小时煮坏的，不是被平均数。');
end;

end.
