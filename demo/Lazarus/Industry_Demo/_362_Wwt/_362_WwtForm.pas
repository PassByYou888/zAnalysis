unit _362_WwtForm;

{$mode objfpc}{$H+}

{

  Window for demo 362 - ammonia nitrogen four hours ahead.

  The left card is the last five days of the outlet: the actual reading, the
  permit line at 25 mg/L, the hours the plant broke it, the rain that diluted
  the sewer, and the chosen route's four hour forecast drawn where it lands,
  not where it was made.  An alarm that fires at the right hour is a forecast;
  one that fires at the crossing is a measurement with extra steps.

  The right card is the last thirty days as a calendar: each column a day, each
  row an hour, red where the water broke the permit, blue where it rained, and a
  coloured frame where the route would have alarmed.  Under it the five routes
  with the two numbers that matter - hours of warning, and the bill.

      header
      KPI (earliest warning / cheapest / permit hours / money)
      +---------------------------+-------------------------+
      | five days, actual+forecast| thirty days of alarms   |
      |                           | five routes and bills   |
      +---------------------------+-------------------------+
      bottom: route picker, export, about

  Ported from S:\Industry_Demo\_362_Wwt\_362_WwtForm.pas (VCL).  The widget set
  is LCL now, so:

  * `TEncoding.UTF8` / `TStringList.SaveToFile(name, enc)` do not exist in FPC;
    the csv goes through DemoWriteCsv, which writes the same utf-8 with a BOM.
  * `TPngImage` / `TJPEGImage` / `GetDC` + `BitBlt` are gone: the preview and the
    window image go through the shared SaveBitmapAs / CaptureForm helpers.
  * the 0.62 split of the body is a typed Double constant - an untyped real is a
    Single under FPC and `Round(ClientWidth * 0.62)` can land a pixel away.
  * `IfThen(cond, colourA, colourB)` is written as an if: FPC's IfThen overloads
    want a string, an Int64 or a Double, and a TColor fits none of them.
  * `Max(0, Lead)` is spelled `Max(Double(0), Lead)`: with an Integer and a
    Double in the same call FPC cannot pick a `Max` overload.

  Everything else - the five day trace with its 4 mg/L rules and dashed permit
  line, the rain ticks below the axis, the pale red bars for the hours over the
  line, the forecast shifted four hours back so it lands where it was aiming,
  the purple marks where the alarm would have fired, the 30x24 calendar, the
  two rankings under it - is the source layout.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _362_WwtScene;

type
  TWwtForm = class(TForm)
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
    CardTrace: TPanel;
    LblTraceTitle: TLabel;
    LblTraceTag: TLabel;
    PaintTrace: TPaintBox;
    CardAlarm: TPanel;
    LblAlarmTitle: TLabel;
    LblAlarmTag: TLabel;
    PaintAlarm: TPaintBox;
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
    procedure PaintTracePaint(Sender: TObject);
    procedure PaintAlarmPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TWwScene;
    FFatal: string;
    FReady: Boolean;
    FSel: Integer;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawTrace(const C: TCanvas; const W, H: Integer);
    procedure DrawAlarm(const C: TCanvas; const W, H: Integer);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  WwtForm362: TWwtForm;

implementation

{$R *.lfm}

const
  WindowHours = 120;
  { share of the body the trace card takes; the source writes 0.62 }
  CardShare: Double = 0.62;

function C_(const RIn, GIn, BIn: Byte): TColor;
begin
  Result := TColor(RIn or (GIn shl 8) or (BIn shl 16));
end;

var
  CDesk, CCard, CPaper, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber,
  CWater: TColor;

procedure Say(const C: TCanvas; const X, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(X, Y, S); C.Brush.Style := bsSolid;
end;

function Tw(const C: TCanvas; const S: string): Integer;
begin
  Result := C.TextWidth(S);
end;

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Seg(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1; const ADash: Boolean = False);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  if ADash then C.Pen.Style := psDash else C.Pen.Style := psSolid;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Style := psSolid;
  C.Pen.Width := 1;
end;

{ FPC has no IfThen overload for TColor, so the shared harness carries none
  either; this picks one of two colours without an if at every call site. }
function Pick(const ACond: Boolean; const AThen, AElse: TColor): TColor;
begin
  if ACond then Result := AThen else Result := AElse;
end;

function RouteColor(const ARoute: Integer): TColor;
begin
  case ARoute of
    1: Result := CRed;
    2: Result := CAmber;
    3: Result := CBlue;
    4: Result := CWater;
  else
    Result := CGreen;
  end;
end;

{ ---------------------------------------------------------------- lifecycle }

procedure TWwtForm.FormCreate(Sender: TObject);
begin
  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('362 ammonia nitrogen, four hours ahead, five routes');

  CDesk := C_(231, 231, 227);
  CCard := C_(252, 251, 248);
  CPaper := C_(246, 245, 240);
  CRule := C_(208, 207, 200);
  CInk := C_(32, 32, 30);
  CMuted := C_(122, 120, 114);
  CRed := C_(170, 48, 40);
  CGreen := C_(22, 102, 64);
  CBlue := C_(34, 74, 130);
  CAmber := C_(180, 120, 22);
  CWater := C_(38, 96, 112);

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardTrace.Color := CCard;
  CardAlarm.Color := CCard;

  Caption := '362 氨氮四小时';
  LblTitle.Caption := '四 小 时， 够 不 够';
  LblSub.Caption := '362 · 自建 60 天逐时出水氨氮（日曲线＋8 场雨稀释＋12 次冲击负荷）· 前 40 天拟合，后 20 天考试';
  BtnClose.Caption := '关闭';

  LblTraceTitle.Caption := '最 近 五 天： 水 走 到 哪， 预 报 站 在 哪';
  LblTraceTag.Caption := '黑线＝实测，灰虚线＝许可 25 mg/L，红块＝超标，彩线＝预报落点，底部蓝条＝降雨';

  LblAlarmTitle.Caption := '三 十 天 的 每 一 个 小 时';
  LblAlarmTag.Caption := '列＝一天，行＝0 到 23 点；红＝超许可，蓝＝降雨，彩框＝这条路线会报警';

  LblPickCap.Caption := '看哪条路线';
  BtnExport.Caption := '导出五条';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('R1 原样外推');
  ComboPick.Items.Add('R2 六小时均值');
  ComboPick.Items.Add('R3 AR(1)');
  ComboPick.Items.Add('R4 AR(1)+日曲线');
  ComboPick.Items.Add('R5 AR(1)+日曲线+雨');
  ComboPick.ItemIndex := 4;
  FSel := 5;

  FScene := TWwScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TWwtForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TWwtForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('注意那几个只提前一小时的尖峰：报警跟着水走，等于没有报警');
end;

procedure TWwtForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TWwtForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintTrace.Invalidate;
  PaintAlarm.Invalidate;
  if FReady then UpdateStatus('窗口变了，五天曲线与三十天日历按新比例重排');
  FReady := True;
end;

procedure TWwtForm.Layout;
var
  W: Integer;
begin
  W := PanelKpi.ClientWidth - 24;
  if W < 320 then W := 320;
  W := W div 4;
  Cell1.Width := W;
  Cell2.Width := W;
  Cell3.Width := W;
  Cell4.Width := W;
  Cell1.Left := 4;
  Cell2.Left := Cell1.Left + W + 4;
  Cell3.Left := Cell2.Left + W + 4;
  Cell4.Left := Cell3.Left + W + 4;
  CardTrace.Width := Round(PanelBody.ClientWidth * CardShare);
  CardAlarm.Width := PanelBody.ClientWidth - CardTrace.Width;
  CardAlarm.Left := CardTrace.Width;
end;

procedure TWwtForm.UpdateKpi;
var
  S: TWwScene;
  B, L: Integer;
begin
  S := FScene;
  if S = nil then Exit;
  B := S.BestRoute;
  L := S.BestLeadRoute;

  Cap1.Caption := '报 得 最 早 的 那 条';
  Val1.Caption := S.RouteOf(L).Key;
  Det1.Caption := Format('平均提前 %.1f 小时 ／ %s', [S.RouteOf(L).Lead, S.RouteOf(L).Name]);

  Cap2.Caption := '账 单 最 低 的 那 条';
  Val2.Caption := S.RouteOf(B).Key;
  Det2.Caption := Format('%.1f 万/年 ／ 漏 %d 次，误报 %d 次', [S.RouteOf(B).Bill / 10000,
    S.RouteOf(B).Miss, S.RouteOf(B).FalseAl]);

  Cap3.Caption := '这 六 十 天 超 了 多 久';
  Val3.Caption := Format('%d 小时', [S.ExceedHours]);
  Det3.Caption := Format('%d 次超标事件，许可 25 mg/L', [S.EventCount]);

  Cap4.Caption := '最 贵 与 最 便 宜 差';
  Val4.Caption := Format('%.0f 万', [(S.RouteOf(S.WorstRoute).Bill - S.BillOf(B)) / 10000]);
  Det4.Caption := Format('%s %.1f 万 vs %s %.1f 万', [S.RouteOf(S.WorstRoute).Key,
    S.RouteOf(S.WorstRoute).Bill / 10000, S.RouteOf(B).Key, S.RouteOf(B).Bill / 10000]);
end;

procedure TWwtForm.UpdateStatus(const ANote: string);
var
  S: TWwScene;
  I: Integer;
  T: string;
begin
  S := FScene;
  if S = nil then Exit;
  T := '';
  for I := 1 to 5 do
    T := T + Format('%s %.2f  ', [S.RouteOf(I).Key, S.RouteOf(I).Mae]);
  LblStatus.Caption := Format('四小时 MAE（mg/L）：%s／%s', [T, ANote]);
end;

{ ------------------------------------------------------------- left card }

procedure TWwtForm.DrawTrace(const C: TCanvas; const W, H: Integer);
var
  S: TWwScene;
  L, T, AW, AH, I, X, Y, X2, Y2, Lo, Hi, Band, Idx: Integer;
  V, P: Double;

  function YOf(const AV: Double): Integer;
  begin
    Result := T + AH - Round((AV - 8) / 26 * AH);
  end;

begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 54;
  T := 46;
  AW := W - L - 26;
  AH := H - T - 96;
  if AH < 160 then AH := 160;
  Lo := 8;
  Hi := 34;

  Box(C, L, T, L + AW, T + AH, CPaper);

  { horizontal rules every 4 mg/L }
  I := 8;
  while I <= 32 do
    begin
      Y := YOf(I);
      Seg(C, L, Y, L + AW, Y, C_(233, 231, 224));
      Say(C, 12, Y - 7, Format('%d', [I]), 8, CMuted);
      I := I + 4;
    end;
  Say(C, 12, T - 22, 'mg/L', 8, CMuted);

  { the permit line }
  Y := YOf(25);
  Seg(C, L, Y, L + AW, Y, C_(150, 148, 140), 1, True);
  Say(C, L + AW - 92, Y - 16, '许可 25 mg/L', 8, CMuted);

  { rain bands at the bottom }
  for I := 0 to WindowHours - 1 do
    begin
      Idx := WwN - WindowHours + I;
      if S.RainOf(Idx) = 1 then
        begin
          X := L + Round(AW * I / (WindowHours - 1));
          Box(C, X, T + AH + 4, X + 2, T + AH + 12, C_(120, 160, 190));
        end;
    end;
  Say(C, L, T + AH + 14, '降雨', 8, CMuted);

  { the actual line }
  C.Pen.Color := CInk;
  C.Pen.Width := 2;
  for I := 0 to WindowHours - 1 do
    begin
      Idx := WwN - WindowHours + I;
      X := L + Round(AW * I / (WindowHours - 1));
      Y := YOf(S.ValueOf(Idx));
      if Y < T then Y := T;
      if I = 0 then C.MoveTo(X, Y) else C.LineTo(X, Y);
    end;
  C.Pen.Width := 1;

  { the hours over the permit }
  for I := 0 to WindowHours - 1 do
    begin
      Idx := WwN - WindowHours + I;
      if S.ExceedOf(Idx) = 1 then
        begin
          X := L + Round(AW * I / (WindowHours - 1));
          Box(C, X, T + AH - 22, X + 3, T + AH, C_(232, 196, 190));
        end;
    end;

  { the chosen route's forecast, drawn where it lands }
  C.Pen.Color := RouteColor(FSel);
  C.Pen.Width := 2;
  for I := 0 to WindowHours - 1 do
    begin
      Idx := WwN - WindowHours + I - 4;
      if Idx < 0 then Continue;
      P := S.PredOf(FSel, Idx);
      X := L + Round(AW * I / (WindowHours - 1));
      Y := YOf(P);
      if Y < T then Y := T;
      if Y > T + AH then Y := T + AH;
      if I = 0 then C.MoveTo(X, Y) else C.LineTo(X, Y);
    end;
  C.Pen.Width := 1;

  { a vertical mark wherever it would have alarmed }
  for I := 0 to WindowHours - 1 do
    begin
      Idx := WwN - WindowHours + I - 4;
      if Idx < 0 then Continue;
      if S.AlarmOf(FSel, Idx) = 1 then
        begin
          X := L + Round(AW * I / (WindowHours - 1));
          Seg(C, X, T, X, T + AH, C_(170, 120, 200), 1, False);
        end;
    end;

  { day ticks }
  for I := 0 to 5 do
    begin
      X := L + Round(AW * I / 5);
      Seg(C, X, T + AH, X, T + AH + 3, C_(170, 168, 160));
      Say(C, X - 14, T + AH + 26, Format('-%dh', [WindowHours - I * 24]), 8, CMuted);
    end;

  Say(C, L, T - 24, '五 天， 一 百 二 十 个 小 时', 9, CInk, True);
  Say(C, L, H - 18, Format('%s：紫竖线＝它会报警的时刻，彩线＝它四小时前给的值',
    [S.RouteOf(FSel).Key]), 9, CMuted);
end;

{ ------------------------------------------------------------ right card }

procedure TWwtForm.DrawAlarm(const C: TCanvas; const W, H: Integer);
var
  S: TWwScene;
  L, T, CW, CH, RowH, ColW, D, HH, Idx, I, GY, RowT, BarX, BarW, Best, BestL: Integer;
  Day0: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 30;
  T := 46;
  CW := W - L - 12;
  CH := H - T - 190;
  if CH < 160 then CH := 160;
  RowH := CH div 24;
  ColW := CW div 30;
  Day0 := WwN - 30 * 24;

  for D := 0 to 29 do
    begin
      Seg(C, L + D * ColW, T - 6, L + D * ColW, T + CH, C_(238, 236, 229));
      for HH := 0 to 23 do
        begin
          Idx := Day0 + D * 24 + HH;
          if Idx < 0 then Continue;
          GY := T + HH * RowH;
          if S.ExceedOf(Idx) = 1 then
            Box(C, L + D * ColW + 1, GY + 1, L + D * ColW + ColW - 1, GY + RowH - 1,
              C_(206, 96, 84))
          else if S.RainOf(Idx) = 1 then
            Box(C, L + D * ColW + 1, GY + 1, L + D * ColW + ColW - 1, GY + RowH - 1,
              C_(206, 222, 232));
          if S.AlarmOf(FSel, Idx) = 1 then
            begin
              C.Pen.Color := RouteColor(FSel);
              C.Pen.Width := 2;
              C.Brush.Style := bsClear;
              C.Rectangle(L + D * ColW + 2, GY + 2, L + D * ColW + ColW - 2, GY + RowH - 2);
              C.Pen.Width := 1;
              C.Brush.Style := bsSolid;
            end;
        end;
    end;

  for HH := 0 to 23 do
    if HH mod 4 = 0 then
      Say(C, 6, T + HH * RowH - 6, Format('%02d', [HH]), 8, CMuted);
  Say(C, L, T - 22, '三 十 天， 每 列 一 天， 每 行 一 小 时', 9, CInk, True);
  Say(C, L, T + CH + 6, '红＝超许可，浅蓝＝降雨，彩框＝当前路线报警', 8, CMuted);

  { the five routes }
  RowT := T + CH + 30;
  Best := S.BestRoute;
  BestL := S.BestLeadRoute;
  Say(C, 8, RowT - 18, '路 线', 8, CMuted);
  Say(C, 108, RowT - 18, '提前 h', 8, CMuted);
  Say(C, W - 92, RowT - 18, '万/年', 8, CMuted);
  Seg(C, 6, RowT - 4, W - 8, RowT - 4, CRule);

  BarX := 166;
  BarW := W - BarX - 96;
  if BarW < 50 then BarW := 50;
  RowH := (H - RowT - 14) div 5;
  if RowH > 34 then RowH := 34;
  if RowH < 20 then RowH := 20;
  for I := 1 to 5 do
    begin
      GY := RowT + (I - 1) * RowH;
      if I = BestL then
        begin
          C.Brush.Color := C_(240, 243, 246);
          C.Pen.Style := psClear;
          C.FillRect(Rect(4, GY + 1, W - 6, GY + RowH - 3));
          C.Pen.Style := psSolid;
        end;
      if I = Best then
        begin
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.Brush.Style := bsClear;
          C.Rectangle(4, GY + 1, W - 6, GY + RowH - 3);
          C.Pen.Width := 1;
          C.Brush.Style := bsSolid;
        end;
      Say(C, 8, GY + RowH div 2 - 9, S.RouteOf(I).Key, 9, CInk, True);
      Say(C, 34, GY + RowH div 2 - 9, S.RouteOf(I).Short, 9, CMuted);
      if S.RouteOf(I).Lead > 0 then
        Say(C, 108, GY + RowH div 2 - 9, Format('%.1f', [S.RouteOf(I).Lead]), 9, CInk)
      else
        Say(C, 108, GY + RowH div 2 - 9, '0', 9, CRed);
      { the bar is drawn on a six hour scale, so 6 h fills the row }
      Box(C, BarX, GY + RowH div 2 - 4,
        BarX + Round(BarW * Max(Double(0), S.RouteOf(I).Lead) / 6.0), GY + RowH div 2 + 3,
        Pick(I = BestL, CBlue, C_(160, 158, 150)));
      Say(C, W - 92, GY + RowH div 2 - 9, Format('%.1f', [S.RouteOf(I).Bill / 10000]),
        9, Pick(I = Best, CGreen, CInk));
    end;

  Say(C, 6, H - 14, '蓝底＝提前量最大，绿框＝账单最低；提前量按 6 小时满格画', 8, CMuted);
end;

{ ---------------------------------------------------------------- events }

procedure TWwtForm.PaintTracePaint(Sender: TObject);
begin
  DrawTrace(PaintTrace.Canvas, PaintTrace.ClientWidth, PaintTrace.ClientHeight);
end;

procedure TWwtForm.PaintAlarmPaint(Sender: TObject);
begin
  DrawAlarm(PaintAlarm.Canvas, PaintAlarm.ClientWidth, PaintAlarm.ClientHeight);
end;

procedure TWwtForm.ComboPickChange(Sender: TObject);
begin
  if ComboPick.ItemIndex >= 0 then
    begin
      FSel := ComboPick.ItemIndex + 1;
      PaintTrace.Invalidate;
      PaintAlarm.Invalidate;
      UpdateKpi;
      UpdateStatus(Format('%s：四小时 MAE %.2f mg/L，提前 %.1f 小时，误报 %d 次，漏 %d 次',
        [FScene.RouteOf(FSel).Key, FScene.RouteOf(FSel).Mae, FScene.RouteOf(FSel).Lead,
        FScene.RouteOf(FSel).FalseAl, FScene.RouteOf(FSel).Miss]));
    end;
end;

procedure TWwtForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I, K: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('wwt', '.csv');
  L := TStringList.Create;
  try
    L.Add('route,name,mae_mgL,lead_h,hits,false_alarms,missed_events,bill_yuan_per_year');
    for I := 1 to 5 do
      L.Add(Format('%s,%s,%.4f,%.2f,%d,%d,%d,%.0f',
        [FScene.RouteOf(I).Key, FScene.RouteOf(I).Name, FScene.RouteOf(I).Mae,
        FScene.RouteOf(I).Lead, FScene.RouteOf(I).Hits, FScene.RouteOf(I).FalseAl,
        FScene.RouteOf(I).Miss, FScene.RouteOf(I).Bill]));
    L.Add('');
    L.Add('hour,nh3_mgL,rain,exceed');
    K := WwN - 240;
    for I := K to WwN - 1 do
      L.Add(Format('%d,%.3f,%d,%d', [I, FScene.ValueOf(I), FScene.RainOf(I),
        FScene.ExceedOf(I)]));
    DemoWriteCsv(Fn, L);
    UpdateStatus('五条路线的成绩与最后十天逐时数据已写到 CSV');
  finally
    L.Free;
  end;
end;

procedure TWwtForm.BtnAboutClick(Sender: TObject);
var
  S: TWwScene;
  B, W, L: Integer;
begin
  S := FScene;
  B := S.BestRoute;
  W := S.WorstRoute;
  L := S.BestLeadRoute;
  ShowMessage('演示 362 ／ 氨氮预警：六十天逐时出水氨氮是本程序造的。底子是 19 mg/L，'
    + '叠一条日曲线（凌晨最低、上午十点最高，摆幅正负 4.4 mg/L）、一条四十一周期的慢漂、'
    + '一个 AR 噪声，再灌进 8 场雨（每场近一天，降 4.0 mg/L）和 12 次冲击负荷'
    + '（每次两到四小时，抬 9.0 mg/L）。许可 25 mg/L。'
    + sLineBreak + sLineBreak
    + Format('六十天里一共 %d 个小时超许可，分成 %d 次事件。前四十天用来拟合，后二十天考试。',
      [S.ExceedHours, S.EventCount])
    + sLineBreak + sLineBreak
    + Format('R1 原样外推：把此刻的值当四小时后的值，MAE %.2f mg/L。它只有在报警等于实测时才对。',
      [S.RouteOf(1).Mae])
    + sLineBreak + sLineBreak
    + Format('R2 六小时均值：MAE %.2f mg/L。把尖峰抹平了，也把尖峰的起点抹掉了。',
      [S.RouteOf(2).Mae])
    + sLineBreak + sLineBreak
    + Format('R3 AR(1)：在训练段上拟合一个自回归系数，往前推四步，MAE %.2f mg/L。',
      [S.RouteOf(3).Mae])
    + sLineBreak + sLineBreak
    + Format('R4 先减掉日曲线再自回归，四步后再把日曲线加回去：MAE %.2f mg/L。'
      + '同一个模型，只是告诉它"现在是几点"。', [S.RouteOf(4).Mae])
    + sLineBreak + sLineBreak
    + Format('R5 再加一个降雨指示变量：MAE %.2f mg/L。雨一来管网稀释，进水氨氮掉，'
      + '这条信息不在数值里，只在场站日志里。', [S.RouteOf(5).Mae])
    + sLineBreak + sLineBreak
    + Format('账：漏一次超标 4.5 万（排污许可），误报一次 0.15 万（多投碳源、多打几个电话）。'
      + '提前量最大的 %s 平均提前 %.1f 小时；账单最低的是 %s，一年 %.1f 万；'
      + '最贵的 %s 一年 %.1f 万。',
      [S.RouteOf(L).Key, S.RouteOf(L).Lead, S.RouteOf(B).Key, S.RouteOf(B).Bill / 10000,
      S.RouteOf(W).Key, S.RouteOf(W).Bill / 10000])
    + sLineBreak + sLineBreak
    + '这个 demo 想说的不是"模型越复杂越好"。R4 和 R3 是同一个 AR(1)，差别只有一句'
    + '"现在是几点"；R5 和 R4 也只差一个降雨标记。四小时的提前量，几乎全部来自'
    + '那两个不在数值序列里的变量。');
end;

procedure TWwtForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TWwtForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Max(600, PaintTrace.ClientWidth);
    Bmp.Height := Max(420, PaintTrace.ClientHeight);
    DrawTrace(Bmp.Canvas, Bmp.Width, Bmp.Height);
    { the file must be a real png under its .png name, not a bmp }
    Result := SaveBitmapAs(Bmp, AFileName);
  finally
    Bmp.Free;
  end;
end;

function TWwtForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TWwtForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TWwtForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
end;

procedure TWwtForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintTrace.Invalidate;
  PaintAlarm.Invalidate;
  PaintTrace.Update;
  PaintAlarm.Update;
end;

end.
