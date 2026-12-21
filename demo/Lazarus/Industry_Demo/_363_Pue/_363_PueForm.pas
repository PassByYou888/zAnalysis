unit _363_PueForm;

{$mode objfpc}{$H+}

{

  Window for demo 363 - the chilled water setpoint at a data centre.

  The left card is the machine itself: three curves of COP against supply water
  temperature, one per wet bulb day (a cool day, a mild one, a wet one).  Raising
  the supply temperature always walks up the curve, which is why every operator
  wants to do it.  The clouds of dots are the hours of the chosen policy sitting
  on the curve of the weather they actually met - red dots are the hours the
  humidity rule was broken.

  The right card is the bill: three segments per policy, chiller, air side and
  the reheat coil that only exists on wet days, plus the PUE and the risk hours.
  The oracle at the bottom is what the same year would have cost with a
  forecaster on the roof.

  Ported from S:\Industry_Demo\_363_Pue\_363_PueForm.pas (VCL).  The widget set
  is LCL now, so:

  * `TEncoding.UTF8` / `TStringList.SaveToFile(name, enc)` do not exist in FPC;
    the csv goes through DemoWriteCsv, which writes the same utf-8 with a BOM.
  * `TPngImage` / `TJPEGImage` / `GetDC` + `BitBlt` are gone: the preview and the
    window image go through the shared SaveBitmapAs / CaptureForm helpers.
  * the 0.55 split of the body is a typed Double constant - an untyped real is a
    Single under FPC and `Round(ClientWidth * 0.55)` can land a pixel away.
  * three `IfThen(cond, colourA, colourB)` calls (two with a TColor, one with an
    Integer) are written through `Pick`, because FPC's IfThen overloads want a
    string, an Int64 or a Double and neither a TColor nor a bare Boolean fits.

  Everything else - the 6 to 12 C grid, the four horizontal rules at 2 COP
  steps, the three thick wet bulb curves sampled every 0.1 C, the 720 dots at
  every fourth hour, the three segment bars scaled to the worst policy, the
  green wash on the cheapest row, the pale rule under each row - is the source
  layout.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _363_PueScene;

type
  TPueForm = class(TForm)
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
    CardCop: TPanel;
    LblCopTitle: TLabel;
    LblCopTag: TLabel;
    PaintCop: TPaintBox;
    CardBill: TPanel;
    LblBillTitle: TLabel;
    LblBillTag: TLabel;
    PaintBill: TPaintBox;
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
    procedure PaintCopPaint(Sender: TObject);
    procedure PaintBillPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TPueScene;
    FFatal: string;
    FReady: Boolean;
    FSel: Integer;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawCop(const C: TCanvas; const W, H: Integer);
    procedure DrawBill(const C: TCanvas; const W, H: Integer);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  PueForm363: TPueForm;

implementation

{$R *.lfm}

const
  { share of the body the COP card takes; the source writes 0.55 }
  CardShare: Double = 0.55;

function C_(const RIn, GIn, BIn: Byte): TColor;
begin
  Result := TColor(RIn or (GIn shl 8) or (BIn shl 16));
end;

var
  CDesk, CCard, CPaper, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber,
  CTeal: TColor;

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

{ FPC has no IfThen overload for TColor, so this picks one of two colours
  without an if at every call site. }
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
    4: Result := CTeal;
  else
    Result := CGreen;
  end;
end;

{ ---------------------------------------------------------------- lifecycle }

procedure TPueForm.FormCreate(Sender: TObject);
begin
  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('363 chilled water setpoint, five policies over 120 synthetic days');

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
  CTeal := C_(20, 106, 110);

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardCop.Color := CCard;
  CardBill.Color := CCard;

  Caption := '363 冷冻水温度';
  LblTitle.Caption := '提 高 一 度， 省 多 少';
  LblSub.Caption := '363 · 自建 120 天逐时机房（IT 800 kW，春季到夏季）· 冷机按卡诺效率建模，湿球决定冷凝温度';
  BtnClose.Caption := '关闭';

  LblCopTitle.Caption := '机 器 的 脾 气： COP 对 供 水 温 度';
  LblCopTag.Caption := '三条粗线＝湿球 8 / 16 / 24 度；点＝当前策略每个小时落在它那天的那条线上，红点＝湿度违规';

  LblBillTitle.Caption := '五 条 策 略 的 年 账';
  LblBillTag.Caption := '深蓝＝冷机，青＝风侧与水泵，红＝只有湿天才会出现的再热除湿';

  LblPickCap.Caption := '看哪条策略';
  BtnExport.Caption := '导出五条';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('R1 固定 7 度');
  ComboPick.Items.Add('R2 固定 10 度');
  ComboPick.Items.Add('R3 按室外重置');
  ComboPick.Items.Add('R4 按负载重置');
  ComboPick.Items.Add('R5 逐时最优');
  ComboPick.ItemIndex := 4;
  FSel := 5;

  FScene := TPueScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TPueForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TPueForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('先看 R2 的红点：固定 10 度在湿天省下来的电，全赔进再热里');
end;

procedure TPueForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TPueForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintCop.Invalidate;
  PaintBill.Invalidate;
  if FReady then UpdateStatus('窗口变了，COP 曲线与年账条按新比例重排');
  FReady := True;
end;

procedure TPueForm.Layout;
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
  CardCop.Width := Round(PanelBody.ClientWidth * CardShare);
  CardBill.Width := PanelBody.ClientWidth - CardCop.Width;
  CardBill.Left := CardCop.Width;
end;

procedure TPueForm.UpdateKpi;
var
  S: TPueScene;
  B: Integer;
begin
  S := FScene;
  if S = nil then Exit;
  B := S.BestRoute;

  Cap1.Caption := '最 省 电 的 那 条';
  Val1.Caption := S.RouteOf(B).Key;
  Det1.Caption := Format('%.0f MWh/年 ／ PUE %.3f', [S.RouteOf(B).Kwh / 1000,
    S.RouteOf(B).Pue]);

  Cap2.Caption := '选 中 这 条 的 PUE';
  Val2.Caption := Format('%.3f', [S.RouteOf(FSel).Pue]);
  Det2.Caption := Format('制冷 %.0f ／ 风侧 %.0f ／ 除湿 %.0f MWh',
    [S.RouteOf(FSel).KwhChiller / 1000, S.RouteOf(FSel).KwhFan / 1000,
    S.RouteOf(FSel).KwhExtra / 1000]);

  Cap3.Caption := '湿 度 违 规 小 时';
  Val3.Caption := Format('%d 小时', [S.RouteOf(FSel).RiskHours]);
  Det3.Caption := '湿球高于 20 度还把供水推到 9.2 度以上';

  Cap4.Caption := '一 年 电 费 差';
  Val4.Caption := Format('%.0f 万', [(S.RouteOf(S.WorstRoute).Bill
    - S.RouteOf(B).Bill) / 10000]);
  Det4.Caption := Format('%s %.0f 万 vs %s %.0f 万', [S.RouteOf(S.WorstRoute).Key,
    S.RouteOf(S.WorstRoute).Bill / 10000, S.RouteOf(B).Key,
    S.RouteOf(B).Bill / 10000]);
end;

procedure TPueForm.UpdateStatus(const ANote: string);
var
  S: TPueScene;
  I: Integer;
  T: string;
begin
  S := FScene;
  if S = nil then Exit;
  T := '';
  for I := 1 to 5 do
    T := T + Format('%s %.2f  ', [S.RouteOf(I).Key, S.RouteOf(I).Pue]);
  LblStatus.Caption := Format('PUE：%s／%s', [T, ANote]);
end;

{ ------------------------------------------------------------- left card }

procedure TPueForm.DrawCop(const C: TCanvas; const W, H: Integer);
var
  S: TPueScene;
  L, T, AW, AH, I, K, X, Y, X2, Y2: Integer;
  Ts, V, Lo, Hi: Double;
  Wet: array [0 .. 2] of Double;

  function XOf(const ATs: Double): Integer;
  begin
    Result := L + Round((ATs - 6.0) / 6.0 * AW);
  end;

  function YOf(const ACop: Double): Integer;
  begin
    Result := T + AH - Round((ACop - 2.0) / 8.0 * AH);
  end;

begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 56;
  T := 52;
  AW := W - L - 96;
  AH := H - T - 96;
  if AH < 160 then AH := 160;
  Lo := 6.0;
  Hi := 12.0;

  Box(C, L, T, L + AW, T + AH, CPaper);

  for I := 0 to 6 do
    begin
      X := XOf(Lo + I);
      Seg(C, X, T, X, T + AH, C_(233, 231, 224));
      Say(C, X - 8, T + AH + 6, Format('%.0f', [Lo + I]), 8, CMuted);
    end;
  for I := 0 to 4 do
    begin
      Y := YOf(2.0 + I * 2);
      Seg(C, L, Y, L + AW, Y, C_(233, 231, 224));
      Say(C, 18, Y - 7, Format('%.0f', [2.0 + I * 2]), 8, CMuted);
    end;
  Say(C, 12, T - 22, 'COP', 8, CMuted);
  Say(C, L + AW - 60, T + AH + 24, '供水 度', 8, CMuted);

  Wet[0] := 8.0;
  Wet[1] := 16.0;
  Wet[2] := 24.0;
  for I := 0 to 2 do
    begin
      case I of
        0: C.Pen.Color := CBlue;
        1: C.Pen.Color := CAmber;
      else
        C.Pen.Color := CRed;
      end;
      C.Pen.Width := 3;
      Ts := Lo;
      while Ts <= Hi + 0.001 do
        begin
          V := S.CopAt(Ts, Wet[I]);
          Y := YOf(V);
          X := XOf(Ts);
          if Ts = Lo then C.MoveTo(X, Y) else C.LineTo(X, Y);
          Ts := Ts + 0.1;
        end;
      C.Pen.Width := 1;
      Y := YOf(S.CopAt(Hi, Wet[I]));
      Say(C, L + AW + 8, Y - 8, Format('湿球 %.0f', [Wet[I]]), 9, C.Pen.Color, True);
    end;

  { the hours of the chosen policy, on the curve of the weather they met }
  for K := 0 to S.Count - 1 do
    if (K mod 4) = 0 then
      begin
        Ts := S.TsOf(FSel, K);
        V := S.CopAt(Ts, S.TwbOf(K));
        X := XOf(Ts);
        Y := YOf(V);
        if (Y >= T) and (Y <= T + AH) then
          begin
            if S.RiskOf(FSel, K) = 1 then
              begin
                C.Brush.Color := CRed;
                C.Pen.Color := CRed;
              end
            else
              begin
                C.Brush.Color := C_(70, 68, 64);
                C.Pen.Color := C_(70, 68, 64);
              end;
            C.Ellipse(X - 2, Y - 2, X + 3, Y + 3);
          end;
      end;

  Say(C, L, T - 26, '同 一 台 冷 机， 水 越 暖 越 省 电', 9, CInk, True);
  Say(C, L, H - 20, '每个点是一个小时：横＝它给的供水温度，纵＝那个湿球下实际拿到的 COP', 9, CMuted);
end;

{ ------------------------------------------------------------ right card }

procedure TPueForm.DrawBill(const C: TCanvas; const W, H: Integer);
var
  S: TPueScene;
  I, GY, RowH, BarX, BarW, Best, MaxKwh, Total: Integer;
  F: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  Best := S.BestRoute;
  MaxKwh := 1;
  for I := 1 to 5 do
    if Round(S.RouteOf(I).Kwh / 1000) > MaxKwh then
      MaxKwh := Round(S.RouteOf(I).Kwh / 1000);

  BarX := 86;
  BarW := W - BarX - 96;
  if BarW < 80 then BarW := 80;
  RowH := (H - 90) div 5;
  if RowH > 74 then RowH := 74;
  if RowH < 42 then RowH := 42;

  Say(C, 8, 24, '每 年 电 量（MWh）', 9, CInk, True);
  Say(C, W - 92, 24, 'PUE ｜ 万/年', 8, CMuted);

  for I := 1 to 5 do
    begin
      GY := 44 + (I - 1) * RowH;
      if I = Best then
        begin
          C.Brush.Color := C_(240, 245, 240);
          C.Pen.Style := psClear;
          C.FillRect(Rect(4, GY - 2, W - 6, GY + RowH - 8));
          C.Pen.Style := psSolid;
        end;
      Say(C, 8, GY + 2, S.RouteOf(I).Key, 9, RouteColor(I), True);
      Say(C, 32, GY + 2, S.RouteOf(I).Short, 9, CMuted);
      Say(C, 8, GY + 18, Format('%.0f', [S.RouteOf(I).Kwh / 1000]), 9, CInk);
      Say(C, 8, GY + 32, 'MWh', 7, CMuted);

      F := S.RouteOf(I).KwhChiller / 1000 / MaxKwh * BarW;
      Box(C, BarX, GY + 2, BarX + Round(F), GY + 20, C_(52, 84, 122));
      F := S.RouteOf(I).KwhFan / 1000 / MaxKwh * BarW;
      Box(C, BarX + Round(S.RouteOf(I).KwhChiller / 1000 / MaxKwh * BarW), GY + 2,
        BarX + Round(S.RouteOf(I).KwhChiller / 1000 / MaxKwh * BarW + F), GY + 20,
        CTeal);
      F := S.RouteOf(I).KwhExtra / 1000 / MaxKwh * BarW;
      Box(C, BarX + Round((S.RouteOf(I).KwhChiller + S.RouteOf(I).KwhFan) / 1000
        / MaxKwh * BarW), GY + 2,
        BarX + Round((S.RouteOf(I).KwhChiller + S.RouteOf(I).KwhFan) / 1000
        / MaxKwh * BarW + F), GY + 20, CRed);

      Say(C, BarX, GY + 24, Format('%.3f', [S.RouteOf(I).Pue]), 9,
        Pick(I = Best, CGreen, CInk), I = Best);
      if S.RouteOf(I).RiskHours > 20 then
          Say(C, BarX + 52, GY + 24, Format('%d h 违规', [S.RouteOf(I).RiskHours]), 8, CRed)
      else
          Say(C, BarX + 52, GY + 24, Format('%d h 违规', [S.RouteOf(I).RiskHours]), 8, CMuted);
      Say(C, W - 92, GY + 8, Format('%.0f 万', [S.RouteOf(I).Bill / 10000]), 10,
        Pick(I = Best, CGreen, CInk), True);
      Seg(C, 6, GY + RowH - 6, W - 8, GY + RowH - 6, C_(236, 234, 228));
    end;

  Total := Round(S.RouteOf(S.WorstRoute).Bill - S.RouteOf(Best).Bill);
  Say(C, 8, H - 20, Format('最贵与最省一年差 %d 万，电价 0.65 元/kWh', [Total div 10000]),
    9, CInk, True);
end;

{ ---------------------------------------------------------------- events }

procedure TPueForm.PaintCopPaint(Sender: TObject);
begin
  DrawCop(PaintCop.Canvas, PaintCop.ClientWidth, PaintCop.ClientHeight);
end;

procedure TPueForm.PaintBillPaint(Sender: TObject);
begin
  DrawBill(PaintBill.Canvas, PaintBill.ClientWidth, PaintBill.ClientHeight);
end;

procedure TPueForm.ComboPickChange(Sender: TObject);
begin
  if ComboPick.ItemIndex >= 0 then
    begin
      FSel := ComboPick.ItemIndex + 1;
      PaintCop.Invalidate;
      PaintBill.Invalidate;
      UpdateKpi;
      UpdateStatus(Format('%s：PUE %.3f，%.0f MWh/年，%d 小时湿度违规，%.0f 万/年',
        [FScene.RouteOf(FSel).Key, FScene.RouteOf(FSel).Pue, FScene.RouteOf(FSel).Kwh / 1000,
        FScene.RouteOf(FSel).RiskHours, FScene.RouteOf(FSel).Bill / 10000]));
    end;
end;

procedure TPueForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I, K: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('pue', '.csv');
  L := TStringList.Create;
  try
    L.Add('route,name,kwh_total,kwh_chiller,kwh_airside,kwh_reheat,pue,risk_hours,bill_yuan_per_year');
    for I := 1 to 5 do
      L.Add(Format('%s,%s,%.0f,%.0f,%.0f,%.0f,%.4f,%d,%.0f',
        [FScene.RouteOf(I).Key, FScene.RouteOf(I).Name, FScene.RouteOf(I).Kwh,
        FScene.RouteOf(I).KwhChiller, FScene.RouteOf(I).KwhFan,
        FScene.RouteOf(I).KwhExtra, FScene.RouteOf(I).Pue,
        FScene.RouteOf(I).RiskHours, FScene.RouteOf(I).Bill]));
    L.Add('');
    L.Add('hour,load_kW,tout_C,twb_C,ts_C,chiller_kW');
    for K := 0 to FScene.Count - 1 do
      if (K mod 24) = 0 then
        L.Add(Format('%d,%.1f,%.1f,%.1f,%.2f,%.1f',
          [K, FScene.LoadOf(K), FScene.ToutOf(K), FScene.TwbOf(K),
          FScene.TsOf(FSel, K), FScene.ChillerOf(FSel, K)]));
    DemoWriteCsv(Fn, L);
    UpdateStatus('五条策略的年账已写到 CSV');
  finally
    L.Free;
  end;
end;

procedure TPueForm.BtnAboutClick(Sender: TObject);
var
  S: TPueScene;
  B, W: Integer;
begin
  S := FScene;
  B := S.BestRoute;
  W := S.WorstRoute;
  ShowMessage('演示 363 ／ 冷冻水温度：120 天逐时机房是本程序造的。IT 负载走日曲线'
    + '（800 kW 峰值、夜间七成、周末再降一成、四个月里缓慢增长），室外温度从春天'
    + '12 度爬到夏天 23 度，湿球按干球和一个十七天的湿周期生成。'
    + sLineBreak + sLineBreak
    + '冷机按卡诺效率建模：COP ＝ 0.40 × 蒸发温度 ／ 冷凝温差，蒸发温度'
    + '＝供水＋1.5 度，冷凝温度＝湿球＋11 度。所以供水每高一度，COP 就往上走一点——'
    + '水箱这边永远想让你把温度提上去。'
    + sLineBreak + sLineBreak
    + Format('R1 固定 7 度：PUE %.3f，%.0f MWh。设计工况，谁也不敢动。',
      [S.RouteOf(1).Pue, S.RouteOf(1).Kwh / 1000])
    + sLineBreak + sLineBreak
    + Format('R2 固定 10 度：冷机从 %.0f 掉到 %.0f MWh，可风侧多吹、湿天还要再热除湿，'
      + '一年 %d 小时湿度违规。PUE %.3f，一共 %.0f MWh。',
      [S.RouteOf(1).KwhChiller / 1000, S.RouteOf(2).KwhChiller / 1000,
      S.RouteOf(2).RiskHours, S.RouteOf(2).Pue, S.RouteOf(2).Kwh / 1000])
    + sLineBreak + sLineBreak
    + Format('R3 按室外温度重置：天热了把水提上去，天冷了就降回来，PUE %.3f，'
      + '比什么都不做还贵 %.0f MWh——因为最热的那几个小时，正好是最湿的那几个小时。',
      [S.RouteOf(3).Pue, (S.RouteOf(3).Kwh - S.RouteOf(1).Kwh) / 1000])
    + sLineBreak + sLineBreak
    + Format('R4 按负载重置：机柜轻载时水可以更暖，PUE %.3f。', [S.RouteOf(4).Pue])
    + sLineBreak + sLineBreak
    + Format('R5 逐时最优：每个小时把 6 到 12 度按半度试一遍，取电费最低的那个，'
      + '湿球高于 20 度时不允许超过 9.2 度。PUE %.3f，%.0f MWh，%d 小时违规。',
      [S.RouteOf(5).Pue, S.RouteOf(5).Kwh / 1000, S.RouteOf(5).RiskHours])
    + sLineBreak + sLineBreak
    + Format('一年差：最贵的 %s %.0f 万，最省的 %s %.0f 万，中间 %d 万。',
      [S.RouteOf(W).Key, S.RouteOf(W).Bill / 10000, S.RouteOf(B).Key,
      S.RouteOf(B).Bill / 10000, Round((S.RouteOf(W).Bill - S.RouteOf(B).Bill) / 10000)])
    + sLineBreak + sLineBreak
    + '这个 demo 想说的不是"把水温调高"。是：调高这件事的收益和天气绑在一起，'
    + '而两条规则曲线（按室外、按负载）看的都是自己身边的那个数字，不是湿球。'
    + '一年里最赚钱的那几十个小时，恰好是最湿的那几十个小时——那时候水不能高。');
end;

procedure TPueForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TPueForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Max(600, PaintCop.ClientWidth);
    Bmp.Height := Max(420, PaintCop.ClientHeight);
    DrawCop(Bmp.Canvas, Bmp.Width, Bmp.Height);
    { the file must be a real png under its .png name, not a bmp }
    Result := SaveBitmapAs(Bmp, AFileName);
  finally
    Bmp.Free;
  end;
end;

function TPueForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TPueForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TPueForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
end;

procedure TPueForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintCop.Invalidate;
  PaintBill.Invalidate;
  PaintCop.Update;
  PaintBill.Update;
end;

end.
