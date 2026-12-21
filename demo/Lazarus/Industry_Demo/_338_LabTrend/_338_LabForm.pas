unit _338_LabForm;

{

  Window for demo 338 - lab trend (LCL).

  Ported from S:\Industry_Demo\_338_LabTrend\_338_LabForm.pas.

  Left card is the plot and only the plot: five points eight weeks apart, the
  reference band shaded, one straight line through all five and one dashed line
  through the first three, plus the two days they leave the band.  Right card is
  the same five readings as rulers on one 40..120 scale - so "all normal" is
  visible as five dots climbing inside a green stripe - then the two forecasts
  side by side and the noise-versus-trend sentence.

      header
      KPI (latest / in range / crossing day / lead time)
      +-----------------------------+--------------------+
      | points + band + two lines   | five rulers + two  |
      |                             | forecast cards     |
      +-----------------------------+--------------------+
      bottom: fit picker, export, about

  Port notes:
    * the drawing code is the source's, coordinate for coordinate, so the
      preview can be compared pixel for pixel;
    * `DayMax` / `ValMin` / `ValMax` / `VisitCost` are typed constants: an
      untyped `240.0` is a Single on FPC and the axis scale would be computed at
      7 digits (the 336 trap);
    * pixel coordinates go through `RndHalfUp` (round .5 away from zero), which
      is what Delphi's x87 intermediates do on this backend; the sign branch
      matters because `B - Round(...)` is fed positive values but the helper is
      shared with the demos whose origins are negative;
    * `Min(T + 5, Len)` stays `Math.Min` on Integers, and `Max(560, ...)` likewise
      - both operands are Integers, so no overload ambiguity;
    * `Lines.SaveToFile(name, TEncoding.UTF8)` has no FPC counterpart, so the csv
      goes through `DemoWriteCsv`;
    * the combo takes its index in FormShow behind FSilent (defect #19); the
      source sets index 0 in FormCreate, which fires no OnChange, so `FEarly`
      keeps its default False - the opening plot is the full five-point fit;
    * `FormClose` writes `<exe>_screen.png`, so the click sweep has a picture of
      its last state.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _338_LabScene;

type
  TLabForm = class(TForm)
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
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintPhotoPaint(Sender: TObject);
    procedure PaintCheckPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TLabScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FEarly: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawTrend(const C: TCanvas; const W, H: Integer);
    procedure DrawRulers(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  LabForm338: TLabForm;

implementation

{$R *.lfm}

const
  { typed on purpose: an untyped real constant is a Single on FPC, and the axis
    scales below would then be float32 }
  Lower: Double = 44.0;
  Upper: Double = 104.0;
  DayMax: Double = 240.0;
  ValMin: Double = 40.0;
  ValMax: Double = 120.0;
  VisitCost: Double = 180.0;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

function RndHalfUp(const V: Double): Integer;
begin
  { Delphi's 32-bit backend keeps Double intermediates in 80-bit x87 registers,
    so an exact .5 product rounds away from zero there while FPC on SSE stops on
    the tie and takes the half-to-even branch.  Rounding .5 away from zero is
    what puts the ports on the VCL pixel, and the sign branch keeps a negative
    coordinate from being truncated towards zero. }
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

procedure Dashed(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1);
var
  T, Len, Dx, Dy: Integer;
begin
  { drawn by hand in 5 pixel dashes with a 10 pixel period: a dashed pen style
    is widgetset dependent and would not match the VCL baseline }
  Len := RndHalfUp(Sqrt(Sqr(X2 - X1) + Sqr(Y2 - Y1)));
  if Len <= 0 then Exit;
  Dx := X2 - X1;
  Dy := Y2 - Y1;
  C.Pen.Width := AWidth;
  T := 0;
  while T < Len do
    begin
      C.Pen.Color := AColor;
      C.MoveTo(X1 + Dx * T div Len, Y1 + Dy * T div Len);
      C.LineTo(X1 + Dx * Math.Min(T + 5, Len) div Len, Y1 + Dy * Math.Min(T + 5, Len) div Len);
      Inc(T, 10);
    end;
  C.Pen.Width := 1;
end;

function PickOut(const AValue: Double): TColor;
begin
  if (AValue > 104) or (AValue < 44) then Result := CRed else Result := CGreen;
end;

procedure TLabForm.FormCreate(Sender: TObject);
begin
  { the evidence log starts with the window, so a run that dies still leaves the
    last stage it reached }
  EvidenceBegin('338 lab trend');

  CDesk := C_(232, 236, 238);
  CCard := C_(255, 255, 255);
  CRule := C_(208, 214, 218);
  CInk := C_(28, 34, 40);
  CMuted := C_(110, 118, 128);
  CRed := C_(180, 54, 46);
  CGreen := C_(30, 112, 84);
  CBlue := C_(38, 74, 134);
  CAmber := C_(184, 126, 24);

  FScene := TLabScene.Create;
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

  Caption := '338 检验趋势 — 四次"正常"，第五次才被看见';
  LblTitle.Caption := '检 验 趋 势';
  LblSub.Caption := '338 · 血肌酐 · 5 次随访 · 8 周一次 · 参考区间 44–104 µmol/L';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '点 与 线';
  LblPhotoTag.Caption := '绿带是参考区间，实线穿五点，虚线只穿前三次';
  LblCheckTitle.Caption := '五 次 读 数';
  LblCheckTag.Caption := '每根尺子都是同一条 40–120 的量程，绿段是参考区间';

  LblPickCap.Caption := '用哪条拟合';
  BtnExport.Caption := '导出随访与预测';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('五次全用（第 179 天越界）');
  ComboPick.Items.Add('只用前三次（第 160 天就越界）');
end;

procedure TLabForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TLabForm.FormShow(Sender: TObject);
begin
  { A combo cannot take its index in FormCreate: in an LCL process that reaches
    the widget and dies with EOSError 6 (defect #19).  The source sets index 0
    there, where no OnChange fires, so `FEarly` stays False and the opening plot
    carries the five-point line; that default is what the port keeps. }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先看五个点是不是都在绿带里，再看它们往哪边走');
end;

procedure TLabForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { closing leaves the same evidence a --shot run leaves; the click sweep can
    only be stopped by closing the window, so this is its last picture }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TLabForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TLabForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，量程按新宽度重算');
  FReady := True;
end;

procedure TLabForm.Layout;
var
  W: Integer;
begin
  { four KPI cells share the strip; the plot card takes 58 % of the body here,
    because the two cards are not symmetrical - the rulers are narrow }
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
  CardPhoto.Width := W * 58 div 100;
  if CardPhoto.Width < 480 then CardPhoto.Width := 480;
  if CardPhoto.Width > W - 380 then CardPhoto.Width := W - 380;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TLabForm.UpdateKpi;
var
  S: TLabScene;
begin
  S := FScene;
  Cap1.Caption := '最 近 一 次';
  Val1.Caption := FormatFloat('0', S.Point(4).Value);
  Det1.Caption := 'µmol/L，第 33 周，出界了';

  Cap2.Caption := '在 界 内';
  Val2.Caption := IntToStr(S.InRangeCount) + ' / 5';
  Det2.Caption := '前四次单看都"正常"';

  Cap3.Caption := '越 界 那 天';
  Val3.Caption := '第 ' + FormatFloat('0', S.Fit.CrossDay) + ' 天';
  Det3.Caption := '五点拟合，斜率每月 +' + FormatFloat('0.0', S.SlopePerMonth);

  Cap4.Caption := '早 知 道';
  Val4.Caption := FormatFloat('0', S.WarnLead) + ' 天';
  Det4.Caption := '前三次就拟合，提前这么多';
end;

procedure TLabForm.UpdateStatus(const ANote: string);
var
  S: TLabScene;
  Cross: Double;
begin
  S := FScene;
  if FEarly then Cross := S.EarlyFit.CrossDay else Cross := S.Fit.CrossDay;
  LblStatus.Caption := Format('斜率 %.4f/天 ／ R² %.3f ／ 越界第 %.0f 天 ／ %s',
    [S.Fit.SlopePerDay, S.Fit.R2, Cross, ANote]);
end;

procedure TLabForm.DrawTrend(const C: TCanvas; const W, H: Integer);
var
  S: TLabScene;
  L, T, R, B, I, X, Y, R2, Xc, Yc: Integer;
  YBandTop, YBandBot, YUpper: Integer;
  Ux, Uy, Val, Cross: Double;
  F: TFit;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '血肌酐，八周一次，五个点', 10, CInk, True);
  Say(C, 14, 26, '横轴天，纵轴 µmol/L；四个点在绿带里，第五个点爬出去了', 8, CMuted);

  { the plot area: room for the value labels on the left and the visit captions
    under the axis, never allowed to collapse below 220 x 170 }
  L := 62; T := 60; R := W - 26; B := H - 52;
  if R - L < 220 then R := L + 220;
  if B - T < 170 then B := T + 170;

  Ux := (R - L) / DayMax;
  Uy := (B - T) / (ValMax - ValMin);

  { reference band, drawn before the axes so the axis lines stay crisp }
  YBandTop := B - RndHalfUp((Upper - ValMin) * Uy);
  YBandBot := B - RndHalfUp((Lower - ValMin) * Uy);
  Box(C, L, YBandTop, R, YBandBot, C_(228, 242, 234));
  Seg(C, L, YBandTop, R, YBandTop, C_(150, 196, 172));
  Seg(C, L, YBandBot, R, YBandBot, C_(150, 196, 172));
  Say(C, R - 96, YBandTop + 3, '参考区间 44–104', 7, CGreen);

  Seg(C, L, B, R, B, CInk);
  Seg(C, L, T, L, B, CInk);
  Say(C, L - 34, B - 7, '40', 7, CMuted);
  Say(C, L - 34, T - 2, '120', 7, CMuted);
  Say(C, L, B + 6, '第 1 天', 7, CMuted);
  Say(C, R - 40, B + 6, '第 240 天', 7, CMuted);

  { the solid line through all five, stopped where it meets the upper bound,
    then a vertical dashed ruler at that day }
  F := S.Fit;
  YUpper := B - RndHalfUp((Upper - ValMin) * Uy);
  Cross := F.CrossDay;
  Xc := L + RndHalfUp(Cross * Ux);
  if Xc > R then Xc := R;
  Yc := YUpper;
  C.Pen.Color := CBlue;
  C.Pen.Width := 2;
  C.MoveTo(L, B - RndHalfUp((F.Intercept - ValMin) * Uy));
  C.LineTo(Xc, Yc);
  C.Pen.Width := 1;
  Dashed(C, Xc, T, Xc, B, CBlue, 2);
  Say(C, Xc - 30, T - 2, '第 ' + FormatFloat('0', Cross) + ' 天', 8, CBlue, True);

  { the same thing refitted on the first three visits, amber and dashed }
  if FEarly then
    begin
      F := S.EarlyFit;
      Cross := F.CrossDay;
      Xc := L + RndHalfUp(Cross * Ux);
      if Xc > R then Xc := R;
      Dashed(C, L, B - RndHalfUp((F.Intercept + F.SlopePerDay * 0 - ValMin) * Uy), Xc,
        YUpper, CAmber, 2);
      Dashed(C, Xc, T, Xc, B, CAmber, 1);
      Say(C, Xc - 26, T + 14, '第 ' + FormatFloat('0', Cross) + ' 天', 8, CAmber, True);
    end;

  { the five readings: a ring with the value inside it, green while in band }
  for I := 0 to 4 do
    begin
      Val := S.Point(I).Value;
      X := L + RndHalfUp(S.Point(I).Day * Ux);
      Y := B - RndHalfUp((Val - ValMin) * Uy);
      R2 := 6;
      C.Brush.Color := CCard;
      C.Brush.Style := bsSolid;
      C.Pen.Color := PickOut(Val);
      C.Pen.Width := 2;
      C.Ellipse(X - R2, Y - R2, X + R2, Y + R2);
      C.Pen.Width := 1;
      C.Brush.Color := PickOut(Val);
      C.Ellipse(X - 3, Y - 3, X + 3, Y + 3);
      Say(C, X - 4, Y - 22, FormatFloat('0', Val), 8, PickOut(Val), True);
      Say(C, X - 8, B + 18, '第' + IntToStr(I + 1) + '次', 7, CMuted);
    end;

  C.Brush.Style := bsClear;
  Say(C, 14, H - 22, '每一个点单独看都能叫"正常"，连起来是一条每月 +4.1 的路。', 8, CInk, True);
end;

procedure TLabForm.DrawRulers(const C: TCanvas; const W, H: Integer);
var
  S: TLabScene;
  I, Y, BarX, BarW, XBand1, XBand2, X, R2: Integer;
  Val: Double;
  Best: TFit;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '同一条量程上的五次读数', 9, CInk, True);
  Say(C, 14, 24, '绿段 44–104；点在绿段里是"正常"，可位置一次比一次靠右', 8, CMuted);

  BarX := 76;
  BarW := W - BarX - 62;
  if BarW < 120 then BarW := 120;
  XBand1 := BarX + RndHalfUp(BarW * (Lower - 40) / 80);
  XBand2 := BarX + RndHalfUp(BarW * (Upper - 40) / 80);

  Y := 46;
  for I := 0 to 4 do
    begin
      Say(C, 14, Y + 3, '第 ' + IntToStr(I + 1) + ' 次', 8, CMuted);
      Say(C, 14, Y + 15, '第' + IntToStr(1 + I * 8) + '周', 7, C_(150, 156, 164));
      Box(C, BarX, Y + 6, BarX + BarW, Y + 18, C_(240, 242, 244));
      Box(C, XBand1, Y + 6, XBand2, Y + 18, C_(228, 242, 234));
      Val := S.Point(I).Value;
      X := BarX + RndHalfUp(BarW * (Val - 40) / 80);
      if X > BarX + BarW - 2 then X := BarX + BarW - 2;
      C.Brush.Color := CCard;
      C.Brush.Style := bsSolid;
      C.Pen.Color := PickOut(Val);
      C.Pen.Width := 2;
      C.Ellipse(X - 6, Y + 6, X + 6, Y + 18);
      C.Pen.Width := 1;
      C.Brush.Color := PickOut(Val);
      C.Ellipse(X - 3, Y + 9, X + 3, Y + 15);
      SayNum(C, W - 12, Y + 4, FormatFloat('0', Val), 9, PickOut(Val), True);
      if Val > 104 then
        Say(C, W - 54, Y + 15, '出界', 7, CRed);
      Inc(Y, 34);
    end;

  Y := 46 + 5 * 34;
  Seg(C, 14, Y - 4, W - 14, Y - 4, CRule);
  Say(C, 14, Y + 2, '两次拟合，两个越界日', 9, CInk, True);

  if FEarly then Best := S.EarlyFit else Best := S.Fit;
  Inc(Y, 24);

  Say(C, 14, Y, '五点全用', 8, CMuted);
  Say(C, 14, Y + 14, 'R² ' + FormatFloat('0.000', S.Fit.R2), 7, C_(150, 156, 164));
  SayNum(C, W div 2 - 10, Y + 4, '第 ' + FormatFloat('0', S.Fit.CrossDay) + ' 天', 9, CBlue, True);

  Say(C, W div 2 + 12, Y, '只用前三次', 8, CMuted);
  Say(C, W div 2 + 12, Y + 14, 'R² ' + FormatFloat('0.000', S.EarlyFit.R2), 7,
    C_(150, 156, 164));
  SayNum(C, W - 12, Y + 4, '第 ' + FormatFloat('0', S.EarlyFit.CrossDay) + ' 天', 9, CAmber, True);

  { the argument of the demo in one sentence: what the extra appointment buys }
  Inc(Y, 36);
  Say(C, 14, Y, Format('第 16 周就能算出"第 %.0f 天越界"，比第 5 次随访早 %.0f 天；'
    + '多挂一次门诊 %.0f 元，摊到每天 %.2f 元。',
    [S.EarlyFit.CrossDay, S.WarnLead, VisitCost, VisitCost / S.WarnLead]), 8, CInk);

  if Y + 30 < H then
    Say(C, 14, H - 20, Format('最小相邻步长 %.1f 大于测量误差 %.2f：这不是噪声，是真在涨。',
      [S.StepMin, S.MeasErr]), 8, CGreen);
end;

procedure TLabForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  { a paint handler that raises would leave a blank card and no explanation }
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TLabForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawTrend(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TLabForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawRulers(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TLabForm.ComboPickChange(Sender: TObject);
begin
  { the picker toggles the amber dashed line and the status argument; the five
    points, the band and the solid line never move }
  FEarly := ComboPick.ItemIndex = 1;
  PaintPhoto.Invalidate;
  if FEarly then
    UpdateStatus('只喂前三次：越界日从 179 提前到 160')
  else
    UpdateStatus('五点全用：越界第 179 天，可第五次随访已经第 224 天了');
end;

procedure TLabForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  Fn: string;
begin
  { five readings with their in-band flag, then the two fits as summary lines }
  Fn := DemoOutFile('trend', '.csv');
  L := TStringList.Create;
  try
    L.Add('visit,day,value,in_band');
    for I := 0 to 4 do
      L.Add(Format('%d,%.0f,%.0f,%s', [I + 1, FScene.Point(I).Day,
        FScene.Point(I).Value,
        BoolToStr((FScene.Point(I).Value >= 44) and (FScene.Point(I).Value <= 104),
        True)]));
    L.Add(Format('fit5,,,,cross_day=%.1f,slope_day=%.4f,r2=%.4f',
      [FScene.Fit.CrossDay, FScene.Fit.SlopePerDay, FScene.Fit.R2]));
    L.Add(Format('fit3,,,,cross_day=%.1f,slope_day=%.4f,r2=%.4f',
      [FScene.EarlyFit.CrossDay, FScene.EarlyFit.SlopePerDay, FScene.EarlyFit.R2]));
    DemoWriteCsv(Fn, L);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TLabForm.BtnAboutClick(Sender: TObject);
var
  S: TLabScene;
begin
  S := FScene;
  ShowMessage('演示 338 ／ 检验趋势：五个数，四次"正常"。'
    + sLineBreak + sLineBreak
    + '血肌酐 78 → 88 → 96 → 103 → 109，参考区间 44 到 104。'
    + '前四次每一张单子都会印"正常"，因为单点比区间，谁也不会看斜率。'
    + sLineBreak + sLineBreak
    + Format('五点拟合：每天 %.4f，每月 %.2f，R² %.3f，第 %.0f 天越过 104。'
      + '而第五次随访本身就在第 224 天 —— 等它出界，已经晚了 45 天。',
      [S.Fit.SlopePerDay, S.SlopePerMonth, S.Fit.R2, S.Fit.CrossDay])
    + sLineBreak + sLineBreak
    + Format('只用前三次（第 16 周）拟合：越界日提前到第 %.0f 天，比第五次早 %.0f 天。'
      + '多挂一次门诊 180 元，摊到每天 %.2f 元。',
      [S.EarlyFit.CrossDay, S.WarnLead, VisitCost / S.WarnLead])
    + sLineBreak + sLineBreak
    + Format('另外一件事：相邻最小步长 %.1f，测量误差 %.2f。'
      + '步长压不过误差的叫波动，压得过误差的才叫趋势 —— 这里是后者。',
      [S.StepMin, S.MeasErr]));
end;

procedure TLabForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TLabForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the plot card on the left - five points, the band, the solid
    line and its crossing ruler - which is what the Delphi source captures }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(560, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(430, PaintPhoto.ClientHeight);
    DrawTrend(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TLabForm.SaveWindow(const AFileName: string): Boolean;
begin
  { a GDI BitBlt of an LCL window comes back black on this machine; the host
    helper draws the form into a bitmap through the widgetset instead }
  Result := CaptureForm(Self, AFileName);
end;

function TLabForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TLabForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TLabForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
