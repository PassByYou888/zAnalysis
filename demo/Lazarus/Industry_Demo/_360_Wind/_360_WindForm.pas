unit _360_WindForm;

{$mode objfpc}{$H+}

{

  Window for demo 360 - the power curve of a wind turbine.

  The left card is the two thousand records themselves: speed across, power up,
  one dot per ten minutes, dirty records marked so you can see where they sit.
  Over them the five curves.  A curve that fits the cloud is not the same as a
  curve that fits the top of the cloud - and the energy is decided by the top.

  The right card is the parameter table: what each route decided the machine's
  rated power, half-power speed and knee width are, its RMSE, and the yearly
  energy it would promise.  Under the table the money, which is just that
  promise times the price of a kilowatt hour.

      header
      KPI (best route / rmse / AEP error / money)
      +---------------------------+-------------------------+
      | 2000 dots, five curves    | parameter table         |
      |                           | AEP bars                |
      +---------------------------+-------------------------+
      bottom: route picker, export, about

  Ported from S:\Industry_Demo\_360_Wind\_360_WindForm.pas (VCL).  The widget
  set is LCL now, so:

  * `TEncoding.UTF8` / `TStringList.SaveToFile(name, enc)` do not exist in FPC;
    the csv goes through DemoWriteCsv, which writes the same utf-8 with a BOM.
  * `TPngImage` / `TJPEGImage` / `BitBlt` are gone: the preview and the window
    image go through the shared SaveBitmapAs / CaptureForm helpers, so a .png
    is a real png and the window image is the widget set's own frame - PrintWindow
    and BitBlt both come back black on an LCL form.
  * the 0.58 split of the body is a typed Double constant.  An untyped real is
    a Single under FPC, and `Round(ClientWidth * 0.58)` can land a pixel away
    from dcc32; the neighbour values in this suite proved it more than once.
  * `Format('%+.2f%%')` is written `WdSigned(...) + '%'`: the `+` flag is not
    honoured by either compiler (dcc32 throws the whole format string away, FPC
    keeps the tail), so the port prints the digits the column is about.
  * `IfThen(Abs(Dev) < 3, CGreen, CRed)` became an if: FPC's IfThen overloads
    want a string, an Int64 or a Double, and a TColor is none of those cleanly.

  Everything else - the staircase of route 1, the dotted 5200 kW line, the
  green box around the winning row, the axis labels - is the source layout.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _360_WindScene;

type
  TWindForm = class(TForm)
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
    CardPart: TPanel;
    LblPartTitle: TLabel;
    LblPartTag: TLabel;
    PaintPart: TPaintBox;
    CardHeat: TPanel;
    LblHeatTitle: TLabel;
    LblHeatTag: TLabel;
    PaintHeat: TPaintBox;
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
    procedure PaintPartPaint(Sender: TObject);
    procedure PaintHeatPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TWindScene;
    FFatal: string;
    FReady: Boolean;
    FSel: Integer;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawCloud(const C: TCanvas; const W, H: Integer);
    procedure DrawTable(const C: TCanvas; const W, H: Integer);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  WindForm360: TWindForm;

implementation

{$R *.lfm}

const
  { share of the body the scatter card takes; the source writes 0.58 inline }
  PartShare: Double = 0.58;

function C_(const RIn, GIn, BIn: Byte): TColor;
begin
  Result := TColor(RIn or (GIn shl 8) or (BIn shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CViolet: TColor;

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

function RouteColor(const ARoute: Integer): TColor;
begin
  case ARoute of
    1: Result := CRed;
    2: Result := CAmber;
    3: Result := CBlue;
    4: Result := CViolet;
  else
    Result := CGreen;
  end;
end;

procedure TWindForm.FormCreate(Sender: TObject);
begin
  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('360 wind turbine power curve, five routes over 2000 records');

  CDesk := C_(231, 231, 227);
  CCard := C_(252, 251, 248);
  CRule := C_(208, 207, 200);
  CInk := C_(32, 32, 30);
  CMuted := C_(122, 120, 114);
  CRed := C_(170, 48, 40);
  CGreen := C_(22, 102, 64);
  CBlue := C_(34, 74, 130);
  CAmber := C_(180, 120, 22);
  CViolet := C_(120, 58, 122);

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardPart.Color := CCard;
  CardHeat.Color := CCard;

  Caption := '360 风机功率曲线 — 两千个点，一条合同';
  LblTitle.Caption := '两 千 个 点， 一 条 合 同';
  LblSub.Caption := '360 · 自建机组数据（2000 条十分钟记录，8% 限电 5% 停机 3% 结冰）· 真值 5200 kW / 9.2 m/s / 1.35 m/s';
  BtnClose.Caption := '关闭';

  LblPartTitle.Caption := '点 是 数 据，线 是 合 同';
  LblPartTag.Caption := '灰点＝干净记录，红叉＝三种脏记录；彩线＝五条路线拟合出的曲线';

  LblHeatTitle.Caption := '每 条 路 线 认 为 这 台 机 器 是 什 么';
  LblHeatTag.Caption := 'A＝额定功率，v0＝半功率风速，w＝膝宽，右两列＝RMSE 与年发电量误差';

  LblPickCap.Caption := '看哪条线';
  BtnExport.Caption := '导出五条';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('R1 分箱');
  ComboPick.Items.Add('R2 LM');
  ComboPick.Items.Add('R3 Nelder');
  ComboPick.Items.Add('R4 梯度');
  ComboPick.Items.Add('R5 残差筛');
  ComboPick.ItemIndex := 4;
  FSel := 5;

  FScene := TWindScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TWindForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TWindForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('先看那一片停在 0 kW 的红叉：8 m/s 的风、0 的功率，它们会把曲线往下拉');
end;

procedure TWindForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TWindForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPart.Invalidate;
  PaintHeat.Invalidate;
  if FReady then UpdateStatus('窗口变了，散点与曲线按新比例重画');
  FReady := True;
end;

procedure TWindForm.Layout;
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
  CardPart.Width := Round(PanelBody.ClientWidth * PartShare);
  CardHeat.Width := PanelBody.ClientWidth - CardPart.Width;
  CardHeat.Left := CardPart.Width;
end;

procedure TWindForm.UpdateKpi;
var
  S: TWindScene;
  B: Integer;
begin
  S := FScene;
  if S = nil then Exit;
  B := S.BestRoute;

  Cap1.Caption := '哪 条 曲 线 能 签';
  Val1.Caption := S.RouteOf(B).Key;
  Det1.Caption := S.RouteOf(B).Name;

  Cap2.Caption := '它 的 残 差';
  Val2.Caption := FormatFloat('0', S.RouteOf(B).Rmse) + ' kW';
  Det2.Caption := Format('干净点里 %.0f kW；分箱法 %.0f kW', [S.RouteOf(B).Rmse,
    S.RouteOf(1).Rmse]);

  Cap3.Caption := '年 发 电 量 偏 差';
  Val3.Caption := FormatFloat('+0.0;-0.0', S.RouteOf(B).Dev * 100) + '%';
  Det3.Caption := Format('真值 %.2f GWh/台/年', [S.AepTruth / 1e6]);

  Cap4.Caption := '六 十 台 一 年 差';
  Val4.Caption := FormatFloat('0', S.GainPerYear / 10000) + ' 万';
  Det4.Caption := Format('每台 %.1f 万，电价 0.42 元/kWh', [S.GainPerTurbine / 10000]);
end;

procedure TWindForm.UpdateStatus(const ANote: string);
var
  S: TWindScene;
  I: Integer;
  T: string;
begin
  S := FScene;
  if S = nil then Exit;
  T := '';
  for I := 1 to 5 do
    T := T + Format('%s %.0f  ', [S.RouteOf(I).Key, S.RouteOf(I).Rmse]);
  LblStatus.Caption := Format('RMSE（kW）：%s／%s', [T, ANote]);
end;

{ ------------------------------------------------------------- left card }

procedure TWindForm.DrawCloud(const C: TCanvas; const W, H: Integer);
var
  S: TWindScene;
  L, T, AW, AH, I, PX, PY: Integer;
  V, P, MaxP, X, Y: Double;

  procedure OneCurve(const ARoute: Integer; const AThick: Boolean);
  var
    K, BX, BY: Integer;
    X0: Double;
    Col: TColor;
  begin
    Col := RouteColor(ARoute);
    if AThick then
      begin
        C.Pen.Width := 3;
        C.Pen.Color := CInk;
      end
    else
      begin
        C.Pen.Width := 1;
        C.Pen.Color := Col;
      end;
    if ARoute = 1 then
      begin
        { the bin route is a staircase: one flat step per metre per second }
        for K := 0 to 25 do
          begin
            BX := L + Round(K / 25 * AW);
            if K < 25 then
              begin
                if S.BinMean(K) >= 0 then
                    BY := T + AH - Round(S.BinMean(K) / MaxP * AH)
                else
                    BY := T + AH;
                C.MoveTo(BX, BY);
                C.LineTo(L + Round((K + 1) / 25 * AW), BY);
              end;
          end;
      end
    else
      begin
        X0 := 0;
        while X0 <= 25.0 do
          begin
            Y := S.CurveAt(X0, S.RouteOf(ARoute).A, S.RouteOf(ARoute).V0, S.RouteOf(ARoute).W);
            PX := L + Round(X0 / 25 * AW);
            PY := T + AH - Round(Y / MaxP * AH);
            if X0 = 0 then C.MoveTo(PX, PY) else C.LineTo(PX, PY);
            X0 := X0 + 0.08;
          end;
      end;
    C.Pen.Width := 1;
  end;

begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 62;
  T := 34;
  AW := W - L - 22;
  AH := H - T - 74;
  if AH < 200 then AH := 200;
  MaxP := 5600;

  Box(C, L, T, L + AW, T + AH, C_(250, 249, 246));

  for I := 0 to 5 do
    begin
      PX := L + Round(AW * I / 5);
      Seg(C, PX, T, PX, T + AH, C_(236, 235, 229));
      Say(C, PX - 8, T + AH + 6, Format('%d', [I * 5]), 8, CMuted);
    end;
  for I := 0 to 4 do
    begin
      PY := T + AH - Round(AH * I / 4);
      Seg(C, L, PY, L + AW, PY, C_(236, 235, 229));
      Say(C, 8, PY - 7, Format('%d', [Round(MaxP * I / 4)]), 8, CMuted);
    end;
  Seg(C, L, T + AH - Round(AH * 5200 / MaxP), L + AW,
    T + AH - Round(AH * 5200 / MaxP), C_(200, 198, 190), 1, True);
  Say(C, L + AW - 92, T + AH - Round(AH * 5200 / MaxP) - 15, '额定 5200 kW', 8, CMuted);

  { the records: grey when clean, a cross when the record is dirty }
  for I := 0 to S.Count - 1 do
    begin
      V := S.SpeedOf(I);
      P := S.PowerOf(I);
      PX := L + Round(V / 25 * AW);
      PY := T + AH - Round(P / MaxP * AH);
      if PY < T then PY := T;
      if S.KindOf(I) = 0 then
        begin
          C.Brush.Color := C_(176, 174, 166);
          C.FillRect(Rect(PX, PY, PX + 2, PY + 2));
        end
      else
        begin
          Seg(C, PX - 2, PY - 2, PX + 2, PY + 2, C_(208, 130, 122));
          Seg(C, PX - 2, PY + 2, PX + 2, PY - 2, C_(208, 130, 122));
        end;
    end;

  for I := 1 to 5 do
    if I <> FSel then OneCurve(I, False);
  OneCurve(FSel, True);

  Say(C, L, T - 18, '五条曲线，黑色粗线＝当前选中的那条', 9, CInk, True);
  Say(C, L, T + AH + 22, '风速 m/s（横）对功率 kW（纵），一点＝十分钟，共 2000 条', 9, CMuted);
end;

{ ------------------------------------------------------------ right card }

procedure TWindForm.DrawTable(const C: TCanvas; const W, H: Integer);
var
  S: TWindScene;
  I, L, T, RowH, CW, PX, PY, BarH, MaxB, Best: Integer;
  Col: TColor;
  Dev: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 10;
  T := 40;
  RowH := 34;
  CW := W - 24;
  Best := S.BestRoute;

  Say(C, L, T - 18, '参 数 表：每 条 路 线 认 为 的 机 器', 9, CInk, True);
  Say(C, L + 40, T, 'A kW', 8, CMuted);
  Say(C, L + 108, T, 'v0 m/s', 8, CMuted);
  Say(C, L + 176, T, 'w m/s', 8, CMuted);
  Say(C, L + 232, T, 'RMSE', 8, CMuted);
  Say(C, L + 288, T, 'AEP 偏差', 8, CMuted);
  Seg(C, L, T + 18, L + CW, T + 18, CRule);

  for I := 1 to 5 do
    begin
      Col := RouteColor(I);
      PY := T + 24 + (I - 1) * RowH;
      Say(C, L, PY + 8, S.RouteOf(I).Key, 9, Col, True);
      if I = Best then
        begin
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.Brush.Style := bsClear;
          C.Rectangle(L - 3, PY + 1, L + CW, PY + RowH - 6);
          C.Pen.Width := 1;
        end;
      if I = 1 then
          Say(C, L + 40, PY + 8, '分箱', 9, CInk)
      else
          Say(C, L + 40, PY + 8, Format('%.0f', [S.RouteOf(I).A]), 9, CInk);
      if I = 1 then
        begin
          Say(C, L + 108, PY + 8, '-', 9, CMuted);
          Say(C, L + 176, PY + 8, '-', 9, CMuted);
        end
      else
        begin
          Say(C, L + 108, PY + 8, Format('%.2f', [S.RouteOf(I).V0]), 9, CInk);
          Say(C, L + 176, PY + 8, Format('%.2f', [S.RouteOf(I).W]), 9, CInk);
        end;
      Say(C, L + 232, PY + 8, Format('%.0f', [S.RouteOf(I).Rmse]), 9, CInk);
      { the source asks for `%+.2f%%`; dcc32 drops the whole format string on
        the sign flag, so its own column is blank - the port prints the number }
      Dev := S.RouteOf(I).Dev * 100;
      if Abs(Dev) < 3 then Col := CGreen else Col := CRed;
      Say(C, L + 288, PY + 8, WdSigned(Dev, 2) + '%', 9, Col);
    end;

  { the AEP bars: what each route would promise the bank }
  T := T + 24 + 5 * RowH + 26;
  BarH := (H - T - 46) div 5;
  if BarH < 20 then BarH := 20;
  MaxB := 1;
  for I := 1 to 5 do
    if Round(Abs(S.RouteOf(I).Dev) * 10000) > MaxB then MaxB := Round(Abs(S.RouteOf(I).Dev) * 10000);
  Say(C, L, T - 18, '年 发 电 量 偏 差（相对真值）与 六 十 台 的 账', 9, CInk, True);
  for I := 1 to 5 do
    begin
      Col := RouteColor(I);
      PY := T + (I - 1) * BarH;
      Say(C, L, PY + 1, S.RouteOf(I).Key, 9, Col, True);
      Box(C, L + 28, PY + 2, L + 28 + Round((CW - 130) * Abs(S.RouteOf(I).Dev) * 10000 / MaxB),
        PY + BarH - 8, Col);
      Say(C, L + CW - 96, PY + 1, Format('%.0f 万', [S.RouteOf(I).Bill / 10000]), 9, CInk);
    end;
  Say(C, L, H - 16, '电价 0.42 元/kWh，60 台；偏差就是合同里要赔的那笔', 9, CMuted);
end;

{ ---------------------------------------------------------------- events }

procedure TWindForm.PaintPartPaint(Sender: TObject);
begin
  DrawCloud(PaintPart.Canvas, PaintPart.ClientWidth, PaintPart.ClientHeight);
end;

procedure TWindForm.PaintHeatPaint(Sender: TObject);
begin
  DrawTable(PaintHeat.Canvas, PaintHeat.ClientWidth, PaintHeat.ClientHeight);
end;

procedure TWindForm.ComboPickChange(Sender: TObject);
begin
  if ComboPick.ItemIndex >= 0 then
    begin
      FSel := ComboPick.ItemIndex + 1;
      PaintPart.Invalidate;
      UpdateStatus(Format('%s：A %.0f kW，v0 %.2f m/s，w %.2f m/s，RMSE %.0f kW',
        [FScene.RouteOf(FSel).Key, FScene.RouteOf(FSel).A, FScene.RouteOf(FSel).V0,
        FScene.RouteOf(FSel).W, FScene.RouteOf(FSel).Rmse]));
    end;
end;

procedure TWindForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('wind', '.csv');
  L := TStringList.Create;
  try
    L.Add('route,name,A_kW,v0_mps,w_mps,rmse_kW,aep_kWh,dev_pct,inliers,rejects,steps,bill_yuan');
    for I := 1 to 5 do
      L.Add(Format('%s,%s,%.1f,%.3f,%.3f,%.1f,%.0f,%.3f,%d,%d,%d,%.0f',
        [FScene.RouteOf(I).Key, FScene.RouteOf(I).Name, FScene.RouteOf(I).A,
        FScene.RouteOf(I).V0, FScene.RouteOf(I).W, FScene.RouteOf(I).Rmse,
        FScene.RouteOf(I).Aep, FScene.RouteOf(I).Dev * 100, FScene.RouteOf(I).Inliers,
        FScene.RouteOf(I).Rejects, FScene.RouteOf(I).Steps, FScene.RouteOf(I).Bill]));
    DemoWriteCsv(Fn, L);
    UpdateStatus('五条曲线已写到 CSV');
  finally
    L.Free;
  end;
end;

procedure TWindForm.BtnAboutClick(Sender: TObject);
var
  S: TWindScene;
begin
  S := FScene;
  ShowMessage('演示 360 ／ 风机功率曲线：两千条十分钟记录是本程序造的。风速按 Weibull'
    + '（形状 2.1、尺度 7.4）抽样，功率走一条四参数 logistic（5200 kW、9.2 m/s、'
    + '膝宽 1.35 m/s），再加正负 3% 的噪声。'
    + sLineBreak + sLineBreak
    + '然后故意弄脏：8% 的记录被限电（功率打到 62%），5% 的机组停机（同样的风，0 kW），'
    + '3% 的叶片结冰（功率打到 74%）。三种脏各有各的形状，混在一起就是一片'
    + '"在 8 m/s 上贴地"的点——它们不是噪声，是另一种工况。'
    + sLineBreak + sLineBreak
    + Format('R1 按 1 m/s 分箱取平均：RMSE %.0f kW，年发电量偏 %.1f%%。分箱法不拟合，'
      + '所以脏点原封不动进了平均。', [S.RouteOf(1).Rmse, S.RouteOf(1).Dev * 100])
    + sLineBreak + sLineBreak
    + Format('R2 用 Levenberg-Marquardt 拟合 logistic，全部 2000 条一起算：'
      + 'A %.0f、v0 %.2f、w %.2f，RMSE %.0f kW。它被那 16%% 的脏点拖得又矮又胖。',
      [S.RouteOf(2).A, S.RouteOf(2).V0, S.RouteOf(2).W, S.RouteOf(2).Rmse])
    + sLineBreak + sLineBreak
    + Format('R3 换 Nelder-Mead、损失换 Huber，RMSE %.0f kW；R4 用梯度下降解同一个'
      + 'Huber 目标，RMSE %.0f kW。Huber 把大残差压成线性，所以脏点最多只能拉动一点。',
      [S.RouteOf(3).Rmse, S.RouteOf(4).Rmse])
    + sLineBreak + sLineBreak
    { the source writes `%+.2f%%` here too, and its own About box loses this
      whole paragraph to the sign flag; WdSigned is why this one prints }
    + Format('R5 不再换损失，直接换数据：先用 R2 拟合，算残差、取中位数与 MAD，'
      + '把偏离超过 2.5 倍 MAD 的 %d 条扔掉，再在剩下的 %d 条上重拟合。'
      + 'RMSE %.0f kW，年发电量偏 %s%%。',
      [S.RouteOf(5).Rejects, S.RouteOf(5).Inliers, S.RouteOf(5).Rmse,
      WdSigned(S.RouteOf(5).Dev * 100, 2)])
    + sLineBreak + sLineBreak
    + Format('钱：一台一年 %.2f GWh，电价 0.42 元，60 台。%s 的曲线承诺的年发电量'
      + '和真值差 %.0f 万，%s 差 %.0f 万，签 %s 一年少赔 %.0f 万。',
      [S.AepTruth / 1e9 * 1000, S.RouteOf(S.WorstRoute).Key,
      S.RouteOf(S.WorstRoute).Bill / 10000, S.RouteOf(S.BestRoute).Key,
      S.RouteOf(S.BestRoute).Bill / 10000, S.RouteOf(S.BestRoute).Key,
      S.GainPerYear / 10000])
    + sLineBreak + sLineBreak
    + '这个 demo 想说的不是"要筛异常值"。是：功率曲线上最贵的不是随机噪声，'
    + '是那 16% 说得通的"另一个工况"——限电、停机、结冰，每一个都能解释，'
    + '合起来却让曲线每年少承诺 4% 的电。');
end;

procedure TWindForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TWindForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Max(600, PaintPart.ClientWidth);
    Bmp.Height := Max(420, PaintPart.ClientHeight);
    DrawCloud(Bmp.Canvas, Bmp.Width, Bmp.Height);
    { the file must be a real png under its .png name, not a bmp }
    Result := SaveBitmapAs(Bmp, AFileName);
  finally
    Bmp.Free;
  end;
end;

function TWindForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TWindForm.ReportText: string;
begin
  if FFatal <> '' then
      Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
      Result := FScene.Report;
end;

function TWindForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TWindForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPart.Invalidate;
  PaintHeat.Invalidate;
  PaintPart.Update;
  PaintHeat.Update;
end;

end.
