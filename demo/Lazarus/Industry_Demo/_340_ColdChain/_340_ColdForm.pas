unit _340_ColdForm;

{

  Window for demo 340 - the freezer week (LCL).

  Ported from S:\Industry_Demo\_340_ColdChain\_340_ColdForm.pas (VCL).

  Left card is the grid: seven rows of days, eight columns of three-hour slots,
  every cell carrying its own reading and its own colour.  Thirteen of the
  fifty-six cells are warm, and they are not spread out - they sit in two
  corners.  A weekly average cannot show a corner.

  Right card is the two ways of reading the same week (arithmetic mean against
  mean kinetic temperature), the hours, and what the goods are worth now.

      header
      KPI (mean / peak / warm slots / loss)
      +------------------------------+--------------------+
      | 7 x 8 heat grid              | two readings +     |
      |                              | loss + actions     |
      +------------------------------+--------------------+
      bottom: view picker, export, about

  Port notes:
    * the drawing code is the source's, coordinate for coordinate; the only
      change is `Round` -> `RndHalfUp`, because Delphi's 32-bit backend keeps
      the bar-length product in an 80-bit register and rounds a .5 upward while
      FPC on SSE stops on the tie (the 336/337 rule);
    * `Math.Max` is used explicitly for `Max(2, Fill)` and the preview size so no
      Integer/Double overload has to be picked;
    * `Lines.SaveToFile(name, TEncoding.UTF8)` has no FPC counterpart - the csv
      goes through `DemoWriteCsv`;
    * the picker takes its index in FormShow behind FSilent (defect #19);
    * the second picker entry is a dead branch in the source: `DrawDays` just
      calls `DrawGrid`, so switching to "7 个日均" redraws the same grid and only
      the status line changes.  That is kept, with a comment at both ends -
      changing it would be a redesign, not a port;
    * the source's unused `FOutDir` field is dropped: it is assigned in
      FormCreate and never read, and nothing it can do is visible.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _340_ColdScene;

type
  TColdForm = class(TForm)
    PanelTop: TPanel;
    LblTitle: TLabel;
    LblSub: TLabel;
    BtnClose: TButton;
    PanelKpi: TPanel;
    Cell1: TPanel;
    Cap1: TLabel;
    Val1: TLabel;
    Det1: TLabel;
    Cell2: TPanel;
    Cap2: TLabel;
    Val2: TLabel;
    Det2: TLabel;
    Cell3: TPanel;
    Cap3: TLabel;
    Val3: TLabel;
    Det3: TLabel;
    Cell4: TPanel;
    Cap4: TLabel;
    Val4: TLabel;
    Det4: TLabel;
    PanelBody: TPanel;
    CardPhoto: TPanel;
    LblPhotoTitle: TLabel;
    LblPhotoTag: TLabel;
    PaintPhoto: TPaintBox;
    CardCheck: TPanel;
    LblCheckTitle: TLabel;
    LblCheckTag: TLabel;
    PaintCheck: TPaintBox;
    PanelBottom: TPanel;
    LblPickCap: TLabel;
    ComboPick: TComboBox;
    BtnExport: TButton;
    BtnAbout: TButton;
    LblStatus: TLabel;
    TimerResize: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintPhotoPaint(Sender: TObject);
    procedure PaintCheckPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TColdScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FGrid: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawGrid(const C: TCanvas; const W, H: Integer);
    procedure DrawDays(const C: TCanvas; const W, H: Integer);
    procedure DrawVerdict(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
    function LevelColor(const ALevel: Integer): TColor;
    function LevelInk(const ALevel: Integer): TColor;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  ColdForm340: TColdForm;

implementation

{$R *.lfm}

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

function RndHalfUp(const V: Double): Integer;
begin
  { round .5 away from zero; the sign branch is needed because a bar can be
    asked to start at a negative coordinate on the left of the ruler }
  if V >= 0 then
    Result := Trunc(V + 0.5)
  else
    Result := Trunc(V - 0.5);
end;

procedure Say(const C: TCanvas; const X, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(X, Y, S);
  C.Brush.Style := bsSolid;
end;

procedure SayNum(const C: TCanvas; const XRight, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Consolas';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.TextOut(XRight - C.TextWidth(S), Y, S);
  C.Brush.Style := bsSolid;
end;

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Seg(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Width := 1;
end;

procedure TColdForm.FormCreate(Sender: TObject);
begin
  { the run log starts with the window, so a run that dies still says where }
  EvidenceBegin('340 cold chain');

  { the freezer palette is colder than the other cards: blue-grey desk, ink
    rather than black, and a single warm scale for the cells }
  CDesk := C_(226, 231, 236);
  CCard := C_(255, 255, 255);
  CRule := C_(205, 212, 218);
  CInk := C_(26, 32, 38);
  CMuted := C_(106, 114, 122);
  CRed := C_(182, 58, 44);
  CGreen := C_(32, 108, 80);
  CBlue := C_(36, 74, 128);
  CAmber := C_(184, 126, 24);

  FScene := TColdScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardPhoto.Color := CCard;
  CardCheck.Color := CCard;

  Caption := '340 冷链温度 — 周均 −17.1 度，看上去"略有偏差"';
  LblTitle.Caption := '冷 链 一 周';
  LblSub.Caption := '340 · 7 天 × 8 个三小时档 · 56 个读数 · 限值 −18 °C';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '五 十 六 格';
  LblPhotoTag.Caption := '每格一个读数，颜色越暖越危险；越线的是两块，不是均匀分布';
  LblCheckTitle.Caption := '两 种 读 法';
  LblCheckTag.Caption := '同一个星期，算术平均和 MKT 给出两个答案';

  LblPickCap.Caption := '怎么看';
  BtnExport.Caption := '导出 56 个读数';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('看格子（56 个读数）');
  ComboPick.Items.Add('看日均（7 个点）');
  FGrid := True;
end;

procedure TColdForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TColdForm.FormShow(Sender: TObject);
begin
  { A combo cannot take its index in FormCreate: in an LCL process that reaches
    the widget and dies with EOSError 6 (defect #19).  Index 0 is the grid. }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
      FGrid := True;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先看周均，再看格子里的红块在哪两天');
end;

procedure TColdForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TColdForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，格宽按剩余宽度均分');
  FReady := True;
end;

procedure TColdForm.Layout;
var
  W: Integer;
begin
  { four KPI cells; the grid card needs 60 % of the body because eight columns
    of temperatures have to stay readable at the minimum window }
  W := PanelKpi.ClientWidth - 24;
  if W < 320 then W := 320;
  W := W div 4;
  Cell1.Width := W;
  Cell2.Width := W;
  Cell3.Width := W;
  Cell4.Width := W;
  Cell2.Left := Cell1.Left + W;
  Cell3.Left := Cell2.Left + W;
  Cell4.Left := Cell3.Left + W;

  W := PanelBody.ClientWidth;
  CardPhoto.Width := W * 60 div 100;
  if CardPhoto.Width < 520 then CardPhoto.Width := 520;
  if CardPhoto.Width > W - 360 then CardPhoto.Width := W - 360;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TColdForm.UpdateKpi;
var
  S: TColdScene;
begin
  S := FScene;
  Cap1.Caption := '周 均';
  Val1.Caption := FormatFloat('0.0', S.MeanC) + ' °C';
  Det1.Caption := '比限值高 ' + FormatFloat('0.0', S.MeanC + 18) + ' 度';

  Cap2.Caption := '最 高';
  Val2.Caption := FormatFloat('0.0', S.PeakC) + ' °C';
  Det2.Caption := S.DayName(S.PeakDay) + ' ' + IntToStr(S.SlotHour(S.PeakSlot)) + ' 点档';

  Cap3.Caption := '越 线 格';
  Val3.Caption := IntToStr(S.ExceedSlots) + ' / 56';
  Det3.Caption := FormatFloat('0', S.ExceedHours) + ' 小时断链';

  Cap4.Caption := '这 批 货';
  Val4.Caption := FormatFloat('0.0', S.LossPct) + '%';
  Det4.Caption := FormatFloat('#,##0', S.LossYuan) + ' 元受影响';
end;

procedure TColdForm.UpdateStatus(const ANote: string);
var
  S: TColdScene;
begin
  S := FScene;
  LblStatus.Caption := Format('周均 %.2f ／ MKT %.2f ／ 越线 %d 格 %.0f 小时 ／ 货损 %.1f%% ｜ %s',
    [S.MeanC, S.MktC, S.ExceedSlots, S.ExceedHours, S.LossPct, ANote]);
end;

function TColdForm.LevelColor(const ALevel: Integer): TColor;
begin
  case ALevel of
    0: Result := C_(222, 232, 240);
    1: Result := C_(240, 208, 150);
  else
    Result := C_(186, 86, 66);
  end;
end;

function TColdForm.LevelInk(const ALevel: Integer): TColor;
begin
  if ALevel = 2 then Result := CCard else Result := CInk;
end;

procedure TColdForm.DrawGrid(const C: TCanvas; const W, H: Integer);
var
  S: TColdScene;
  I, J, L, T, CW, CH, X, Y: Integer;
  Lv: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '七天 × 八个三小时档', 10, CInk, True);
  Say(C, 14, 26, '格子里是这个档的读数；限值 −18 °C，越线的格子用暖色', 8, CMuted);

  L := 48;
  T := 60;
  CW := (W - L - 16) div 8;
  if CW < 34 then CW := 34;
  CH := (H - T - 62) div 7;
  if CH < 26 then CH := 26;

  { hour ruler along the top, day names down the left }
  for J := 0 to 7 do
    Say(C, L + J * CW + 4, T - 16, IntToStr(S.SlotHour(J)) + '点', 7, CMuted);
  for I := 0 to 6 do
    Say(C, 8, T + I * CH + CH div 2 - 7, S.DayName(I), 8, CInk);

  { the grid itself: one cell per reading, colour by level, ink flips to white
    on the hot cells so -4.2 stays legible on dark red }
  for I := 0 to 6 do
    for J := 0 to 7 do
      begin
        X := L + J * CW;
        Y := T + I * CH;
        Lv := S.LevelOf(S.Temp(I, J));
        Box(C, X + 1, Y + 1, X + CW - 1, Y + CH - 1, LevelColor(Lv));
        Say(C, X + 5, Y + CH div 2 - 7, FormatFloat('0.0', S.Temp(I, J)), 7,
          LevelInk(Lv), Lv > 0);
      end;

  Y := T + 7 * CH + 8;
  Box(C, L, Y, L + 10, Y + 10, LevelColor(0));
  Say(C, L + 14, Y - 2, '达标', 7, CMuted);
  Box(C, L + 52, Y, L + 62, Y + 10, LevelColor(1));
  Say(C, L + 66, Y - 2, '越线', 7, CMuted);
  Box(C, L + 104, Y, L + 114, Y + 10, LevelColor(2));
  Say(C, L + 118, Y - 2, '高于 −8（结构已变）', 7, CMuted);

  C.Brush.Style := bsClear;
  Say(C, 14, H - 22, Format('越线的 %d 格只集中在 %s和%s：周三凌晨一次，周末两天。',
    [S.ExceedSlots, S.DayName(2), S.DayName(5)]), 8, CRed, True);
end;

procedure TColdForm.DrawDays(const C: TCanvas; const W, H: Integer);
begin
  { the source routes the second picker entry here and then calls DrawGrid, so
    the "7 个日均" view draws the same 56 cells.  Left as is on purpose: it is a
    dead branch in the source, not a porting mistake. }
  DrawGrid(C, W, H);
end;

procedure TColdForm.DrawVerdict(const C: TCanvas; const W, H: Integer);
var
  S: TColdScene;
  I, Y, BarX, BarW, Fill, LowY, HighY: Integer;
  Lo, Hi: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '同一个星期，两个温度', 9, CInk, True);
  Say(C, 14, 24, '算术平均把热的时间摊到七天；MKT 按 Arrhenius 加权，摊不掉', 8, CMuted);

  { both readings share one -22 .. -2 ruler so the two bars are comparable, and
    the spec line at -18 is drawn across both of them }
  BarX := 96;
  BarW := W - BarX - 46;
  if BarW < 100 then BarW := 100;
  Lo := -22;
  Hi := -2;

  Y := 52;
  Say(C, 14, Y + 2, '周均', 8, CMuted);
  SayNum(C, W - 12, Y, FormatFloat('0.0', S.MeanC) + '', 9, CBlue, True);
  Box(C, BarX, Y + 4, BarX + BarW, Y + 16, C_(236, 240, 244));
  Fill := BarX + RndHalfUp(BarW * (S.MeanC - Lo) / (Hi - Lo));
  Box(C, BarX, Y + 4, Fill, Y + 16, CBlue);

  Y := 88;
  Say(C, 14, Y + 2, 'MKT', 8, CMuted);
  SayNum(C, W - 12, Y, FormatFloat('0.0', S.MktC), 9, CRed, True);
  Box(C, BarX, Y + 4, BarX + BarW, Y + 16, C_(236, 240, 244));
  Fill := BarX + RndHalfUp(BarW * (S.MktC - Lo) / (Hi - Lo));
  Box(C, BarX, Y + 4, Fill, Y + 16, CRed);

  LowY := Y + 4;
  Fill := BarX + RndHalfUp(BarW * (-18 - Lo) / (Hi - Lo));
  Seg(C, Fill, 50, Fill, LowY + 14, CInk, 2);
  Say(C, Fill + 3, LowY + 16, '限值 −18', 7, CInk);

  Y := 126;
  Seg(C, 14, Y, W - 14, Y, CRule);
  Say(C, 14, Y + 8, '越线的小时', 9, CInk, True);
  Say(C, 14, Y + 30, Format('%d 格 × 3 小时 = %.0f 小时断链', [S.ExceedSlots, S.ExceedHours]),
    9, CRed, True);
  Say(C, 14, Y + 50, '最高一档 −4.2 °C，已经高于 −8 的结构阈值', 8, CMuted);

  Y := Y + 74;
  Seg(C, 14, Y, W - 14, Y, CRule);
  Say(C, 14, Y + 8, '这批货还剩多少', 9, CInk, True);
  SayNum(C, W - 12, Y + 8, FormatFloat('0.0', S.LossPct) + '%', 10, CRed, True);
  Box(C, 14, Y + 30, W - 14, Y + 44, C_(236, 240, 244));
  Fill := RndHalfUp((W - 28) * S.LossPct / 100);
  Box(C, 14, Y + 30, 14 + Math.Max(2, Fill), Y + 44, CRed);
  Say(C, 14, Y + 48, Format('%.0f 小时 × 0.8%% + 结构罚 20%% = %.1f%%，折 %.0f 元。',
    [S.ExceedHours, S.LossPct, S.LossYuan]), 7, CMuted);

  Y := Y + 74;
  Seg(C, 14, Y, W - 14, Y, CRule);
  Say(C, 14, Y + 6, '要做的三件事', 9, CInk, True);
  I := Y + 26;
  { each line is drawn only if it fits, so a short card loses the tail instead
    of stacking three lines on top of each other }
  if I + 14 < H then Say(C, 14, I, '1. 周三凌晨和周六白天，查除霜周期与门封', 8, CInk);
  if I + 32 < H then Say(C, 14, I + 18, '2. 报警阈值从 −12 改到 −16，别等 −8 才响', 8, CInk);
  if I + 50 < H then Say(C, 14, I + 36, '3. 这批货按 51% 折价或转加工，别再进零售', 8, CInk);
end;

procedure TColdForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  { a paint handler that raises would leave a blank card and no explanation }
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TColdForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    if FGrid then
      DrawGrid(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight)
    else
      DrawDays(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TColdForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawVerdict(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TColdForm.ComboPickChange(Sender: TObject);
begin
  FGrid := ComboPick.ItemIndex = 0;
  PaintPhoto.Invalidate;
  if FGrid then
    UpdateStatus('56 格：红块在周三凌晨和周六')
  else
    UpdateStatus('7 个日均：只剩一格越线，其它都被摊平了');
end;

procedure TColdForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I, J: Integer;
  Fn: string;
begin
  { 56 cells first, then the four summary lines the right card quotes }
  Fn := DemoOutFile('freezer_week', '.csv');
  L := TStringList.Create;
  try
    L.Add('day,slot_hour,temp_c,level');
    for I := 0 to 6 do
      for J := 0 to 7 do
        L.Add(Format('%s,%d,%.1f,%d', [FScene.DayName(I), FScene.SlotHour(J),
          FScene.Temp(I, J), FScene.LevelOf(FScene.Temp(I, J))]));
    L.Add(Format('mean,,,,%.2f', [FScene.MeanC]));
    L.Add(Format('mkt,,,,%.2f', [FScene.MktC]));
    L.Add(Format('exceed,,,,%d slots / %.0f h', [FScene.ExceedSlots, FScene.ExceedHours]));
    L.Add(Format('loss,,,,%.1f%% = %.0f yuan', [FScene.LossPct, FScene.LossYuan]));
    DemoWriteCsv(Fn, L);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TColdForm.BtnAboutClick(Sender: TObject);
var
  S: TColdScene;
begin
  S := FScene;
  ShowMessage('演示 340 ／ 冷链温度：一个星期的冷库，56 个三小时档。'
    + sLineBreak + sLineBreak
    + Format('周均 %.1f °C，限值 −18：报表写"略有偏差"。'
      + '可 56 格里 %d 格越线，合计 %.0f 小时，最高 −4.2 °C。',
      [S.MeanC, S.ExceedSlots, S.ExceedHours])
    + sLineBreak + sLineBreak
    + Format('MKT（平均动力学温度）按 Arrhenius 加权：%.1f °C，比周均再暖 %.1f 度。'
      + '热的那几个小时，在算术平均里被冷水稀释，在 MKT 里不会。',
      [S.MktC, S.MktC - S.MeanC])
    + sLineBreak + sLineBreak
    + Format('损失不是按均值算的，是按小时算：%.0f 小时 × 0.8%% = %.0f%%，'
      + '再加峰值结构罚 20%%，合计 %.1f%%，这批货 %.0f 元里剩不下多少。',
      [S.ExceedHours, S.ExceedHours * 0.8, S.LossPct, S.LossYuan])
    + sLineBreak + sLineBreak
    + '结论：冷库不能用周均验收，要用"越线小时数 + 峰值"。'
      + '一个每天看一次均值的系统，永远发现不了凌晨那三小时。');
end;

procedure TColdForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TColdForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the grid alone, which is what the Delphi source captures }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(560, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(420, PaintPhoto.ClientHeight);
    DrawGrid(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TColdForm.SaveWindow(const AFileName: string): Boolean;
begin
  { a GDI BitBlt of an LCL window comes back black on this machine; the host
    helper draws the form into a bitmap through the widgetset instead }
  Result := CaptureForm(Self, AFileName);
end;

function TColdForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TColdForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TColdForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
