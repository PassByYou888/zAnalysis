unit _357_FlashForm;

{

  Window for demo 357 - flash width on a moulded part (LCL).

  Ported from S:\Industry_Demo\_357_Flash\_357_FlashForm.pas (VCL).

  The left card is the strip: six zones of a moulding edge, the parting line
  drawn across all of them, and a red bracket on each zone that is exactly as
  thick as the fin.  Under the strip is the vertical profile of the zone the
  picker names, with the paper level and the half level drawn on it, because
  every route in this demo is a different answer to "where does that fin end".

  The right card is a six by five grid of errors - zones down, routes across -
  shaded from green to red, with the bill columns under it.  A heat map, not a
  curve: the question is not which route is best on average but which zone
  makes a given route lie, and zones are rows.

      header
      KPI (best route / MAE / parts that ship with flash / money)
      +---------------------------+-------------------------+
      | strip + brackets          | 6 x 5 error grid        |
      | profile of one zone       | five bill columns       |
      +---------------------------+-------------------------+
      bottom: zone picker, export, about

  Port notes:

    * the strip is built through ScanLine as in the source, with PByteArray
      dereferenced as Row^[...] (FPC does not auto-dereference a pointer to an
      array the way dcc32 does);
    * shares (0.22 / 0.56 / 0.06) are typed Double constants - an untyped real
      constant is a Single under FPC and 0.22 as a Single moves Round(AW*0.22)
      by a pixel at some card widths;
    * FOutDir was assigned in the source and never read: dropped;
    * the change handler reads the scene on its first line and FormCreate
      assigns ItemIndex before the scene exists; 356 measured that neither dcc32
      nor LCL fires OnChange there, so the nil guard here is insurance, not a
      fix;
    * export goes through DemoWriteCsv, the capture through CaptureForm, and a
      paint exception draws a fault panel instead of leaving the card blank.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _357_FlashScene;

type
  TFlashForm = class(TForm)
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
    FScene: TFlashScene;
    FStrip: Graphics.TBitmap;
    FFatal: string;
    FReady: Boolean;
    FSel: Integer;
    procedure Layout;
    procedure BuildStrip;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPart(const C: TCanvas; const W, H: Integer);
    procedure DrawHeat(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  FlashForm357: TFlashForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_357_Flash';
  CfgParts: Double = 2400000.0;
  CfgTrim: Double = 0.06;
  CfgClaim: Double = 3.20;
  CfgLine: Double = 0.20;
  { the strip card gets 56 percent of the body; the strip itself keeps a fifth
    of the card height so the profile below it has room }
  PartShare: Double = 0.56;
  StripShare: Double = 0.22;
  { the heat ramp saturates at sixty microns, which is three times the line }
  HeatSpan: Double = 0.06;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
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
  C.TextOut(X, Y, S);
  C.Brush.Style := bsSolid;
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
    1: Result := CBlue;
    2: Result := CGreen;
    3: Result := CAmber;
    4: Result := CViolet;
  else
    Result := CRed;
  end;
end;

function HeatColor(const AErr: Double): TColor;
var
  R, G: Integer;
begin
  { green below a thousandth of a millimetre, red at sixty microns and over }
  R := Round(Max(Double(0), Min(Double(1), AErr / HeatSpan)) * 200) + 30;
  G := Round((1 - Max(Double(0), Min(Double(1), AErr / HeatSpan))) * 150) + 40;
  Result := C_(Byte(R), Byte(G), 70);
end;

procedure TFlashForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('357 flash width, five routes over six zones');

  CDesk := C_(232, 231, 225);
  CCard := C_(252, 251, 248);
  CRule := C_(212, 210, 203);
  CInk := C_(34, 33, 30);
  CMuted := C_(120, 118, 112);
  CRed := C_(176, 48, 40);
  CGreen := C_(26, 106, 68);
  CBlue := C_(36, 76, 132);
  CAmber := C_(186, 124, 22);
  CViolet := C_(126, 62, 128);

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

  Caption := '357 注塑飞边 — 六个区，五把尺，四像素的飞边';
  LblTitle.Caption := '四 个 像 素 的 飞 边';
  LblSub.Caption := '357 · 自建模压边缘（0.10–0.36 mm，40 px/mm）· 软肩 1.5 px · 五条路线对同一个真值';
  BtnClose.Caption := '关闭';

  LblPartTitle.Caption := '六 个 区，一 条 分 型 线';
  LblPartTag.Caption := '红括号＝真值厚度；下面＝所选区的剖面';
  LblHeatTitle.Caption := '谁 在 哪 个 区 上 说 谎';
  LblHeatTag.Caption := '行＝区，列＝路线，格里的数＝误差（微米）';

  LblPickCap.Caption := '看哪个区';
  BtnExport.Caption := '导出六区';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('Z1 0.10 mm');
  ComboPick.Items.Add('Z2 0.15 mm');
  ComboPick.Items.Add('Z3 0.20 mm');
  ComboPick.Items.Add('Z4 0.26 mm');
  ComboPick.Items.Add('Z5 0.31 mm');
  ComboPick.Items.Add('Z6 0.36 mm');
  { assigned before the scene exists, see the note in ComboPickChange }
  ComboPick.ItemIndex := 0;
  FSel := 0;

  FStrip := Graphics.TBitmap.Create;
  FScene := TFlashScene.Create;
  try
    FScene.Prepare;
    BuildStrip;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TFlashForm.BuildStrip;
var
  X, Y: Integer;
  P: PByteArray;
  G: Byte;
begin
  if FScene = nil then Exit;
  FStrip.PixelFormat := pf24bit;
  FStrip.Width := FScene.W;
  FStrip.Height := FScene.H;
  for Y := 0 to FScene.H - 1 do
    begin
      P := PByteArray(FStrip.ScanLine[Y]);
      for X := 0 to FScene.W - 1 do
        begin
          G := FScene.Grey[Y * FScene.W + X];
          P^[X * 3] := G;
          P^[X * 3 + 1] := G;
          P^[X * 3 + 2] := G;
        end;
    end;
end;

procedure TFlashForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FStrip.Free;
end;

procedure TFlashForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('先看红括号有多厚，再看剖面在哪儿跌破半深');
end;

procedure TFlashForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TFlashForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPart.Invalidate;
  PaintHeat.Invalidate;
  if FReady then UpdateStatus('窗口变了，括号与剖面按新比例重画');
  FReady := True;
end;

procedure TFlashForm.Layout;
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

procedure TFlashForm.UpdateKpi;
var
  S: TFlashScene;
  B, W: Integer;
begin
  S := FScene;
  if S = nil then Exit;
  B := S.BestRoute;
  W := S.WorstRoute;

  Cap1.Caption := '最 省 的 一 条';
  Val1.Caption := S.RouteOf(B).Key;
  Det1.Caption := S.RouteOf(B).Name;

  Cap2.Caption := '它 的 平 均 误 差';
  Val2.Caption := FormatFloat('0', S.RouteOf(B).Mae * 1000) + ' μm';
  Det2.Caption := Format('六个区里最差 %.0f μm', [S.RouteOf(B).Mae * 1000]);

  Cap3.Caption := '带 飞 边 出 厂 的 比 例';
  Val3.Caption := FormatFloat('0.0', S.RouteOf(B).Miss * 100) + '%';
  Det3.Caption := Format('线上 %.2f mm，读数低了就漏修', [CfgLine]);

  Cap4.Caption := '换 把 尺 一 年 省';
  Val4.Caption := FormatFloat('0', S.GainPerYear / 10000) + ' 万';
  Det4.Caption := Format('每件 %.2f 元', [S.GainPerPart]);
end;

procedure TFlashForm.UpdateStatus(const ANote: string);
var
  S: TFlashScene;
  I: Integer;
  T: string;
begin
  S := FScene;
  if S = nil then Exit;
  T := '';
  for I := 1 to 5 do
    T := T + Format('%s %.0f  ', [S.RouteOf(I).Key, S.RouteOf(I).Mae * 1000]);
  LblStatus.Caption := Format('误差（μm）：%s／%s', [T, ANote]);
end;

{ ------------------------------------------------------------- left card }

procedure TFlashForm.DrawPart(const C: TCanvas; const W, H: Integer);
var
  S: TFlashScene;
  I, L, T, AW, AH, X, Y, PH, PT, PY: Integer;
  V, MinV, MaxV: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 16;
  T := 38;
  AW := W - 32;
  AH := Round(AW * StripShare);
  if AH < 90 then AH := 90;

  C.Brush.Color := C_(244, 243, 239);
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(L, T, L + AW, T + AH));
  C.StretchDraw(Rect(L, T, L + AW, T + AH), FStrip);
  C.Brush.Style := bsClear;
  C.Pen.Color := CRule;
  C.Rectangle(L - 1, T - 1, L + AW + 1, T + AH + 1);

  { the parting line, and one bracket per zone as thick as the fin really is }
  Seg(C, L, T + Round(AH * 140 / 300), L + AW, T + Round(AH * 140 / 300), CBlue, 1, True);
  for I := 0 to 5 do
    begin
      X := L + Round((S.ZoneX0(I) + 100) / S.W * AW);
      PY := T + Round(AH * 140 / 300);
      Seg(C, X - 3, PY, X + 3, PY, CRed, 2);
      Seg(C, X - 3, PY + Round(S.TrueOf(I) * 40 / 300 * AH),
        X + 3, PY + Round(S.TrueOf(I) * 40 / 300 * AH), CRed, 2);
      Seg(C, X - 3, PY, X - 3, PY + Round(S.TrueOf(I) * 40 / 300 * AH), CRed, 1);
      Say(C, X - 12, T + AH + 4, Format('%.2f', [S.TrueOf(I)]), 9, CMuted);
    end;
  Say(C, L, T + AH + 22, '蓝虚线＝分型线（真值从这条线往下量）· 红括号＝毫米真值',
    9, CMuted);

  { the profile of the chosen zone: the fin is five pixels of it }
  PT := T + AH + 44;
  PH := H - PT - 34;
  if PH < 90 then PH := 90;
  Say(C, L, PT - 14, Format('Z%d 的竖剖面（20 列平均），往上＝亮', [FSel + 1]), 9, CInk, True);
  Box(C, L, PT, L + AW, PT + PH, C_(250, 249, 246));
  MinV := 255;
  MaxV := 0;
  for Y := 100 to 199 do
    begin
      V := S.ProfileAt(Y);
      if V < MinV then MinV := V;
      if V > MaxV then MaxV := V;
    end;
  if MaxV - MinV < 20 then MaxV := MinV + 20;
  Seg(C, L, PT + PH, L + AW, PT + PH, CRule, 1);
  for Y := 100 to 198 do
    begin
      X := L + Round((Y - 100) / 99 * AW);
      PY := PT + PH - Round((S.ProfileAt(Y) - MinV) / (MaxV - MinV) * PH);
      if Y = 100 then C.MoveTo(X, PY) else C.LineTo(X, PY);
    end;
  { the paper level and the half level, which is where R4 puts its answer }
  V := (S.ProfileAt(180) + S.ProfileAt(185) + S.ProfileAt(190)) / 3;
  Seg(C, L, PT + PH - Round((V - MinV) / (MaxV - MinV) * PH), L + AW,
    PT + PH - Round((V - MinV) / (MaxV - MinV) * PH), CGreen, 1, True);
  Seg(C, L, PT + PH - Round(((V + 120) / 2 - MinV) / (MaxV - MinV) * PH), L + AW,
    PT + PH - Round(((V + 120) / 2 - MinV) / (MaxV - MinV) * PH), CBlue, 1, True);
  Say(C, L + AW - 96, PT + 4, '绿＝纸面，蓝＝半深', 9, CMuted);
  Say(C, L, PT + PH + 4, Format('Z%d：真值 %.3f mm，%s 读到 %.3f mm', [FSel + 1,
    S.TrueOf(FSel), S.RouteOf(S.BestRoute).Key, S.MeasOf(S.BestRoute, FSel)]),
    9, CInk);
end;

{ ------------------------------------------------------------ right card }

procedure TFlashForm.DrawHeat(const C: TCanvas; const W, H: Integer);
var
  S: TFlashScene;
  I, K, L, T, CW, CH, CellW, CellH, PX, PY, BillH, BarW, MaxBill, Best: Integer;
  Err, V: Double;
  Col: TColor;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 54;
  T := 52;
  CW := W - 74;
  CH := Round(H * 0.42);
  Best := S.BestRoute;
  CellW := CW div 5;
  CellH := CH div 6;

  for K := 0 to 4 do
    begin
      Col := RouteColor(K + 1);
      Say(C, L + K * CellW + 6, T - 18, S.RouteOf(K + 1).Key, 10, Col, K + 1 = Best);
    end;
  for I := 0 to 5 do
    Say(C, 8, T + I * CellH + CellH div 2 - 8, Format('Z%d', [I + 1]), 9, CMuted);

  for I := 0 to 5 do
    for K := 0 to 4 do
      begin
        Err := Abs(S.MeasOf(K + 1, I) - S.TrueOf(I));
        PX := L + K * CellW;
        PY := T + I * CellH;
        Box(C, PX + 1, PY + 1, PX + CellW - 1, PY + CellH - 1, HeatColor(Err));
        Say(C, PX + 6, PY + 4, Format('%.0f', [Err * 1000]), 9, C_(255, 255, 255), True);
      end;
  C.Pen.Color := CRule;
  C.Brush.Style := bsClear;
  C.Rectangle(L, T, L + CellW * 5, T + CellH * 6);
  Say(C, L, T + CellH * 6 + 6, Format('格里的数＝误差（μm），绿到红＝零到 %.0f μm',
    [60.0]), 9, CMuted);

  { bills }
  BillH := H - (T + CellH * 6 + 46) - 30;
  if BillH < 46 then BillH := 46;
  MaxBill := 1;
  for I := 1 to 5 do
    if Round(S.RouteOf(I).Bill) > MaxBill then MaxBill := Round(S.RouteOf(I).Bill);
  BarW := (CW - 12) div 5 - 8;
  for I := 1 to 5 do
    begin
      Col := RouteColor(I);
      PX := L + (I - 1) * (BarW + 8);
      PY := T + CellH * 6 + 44;
      V := S.RouteOf(I).Bill / MaxBill;
      Box(C, PX, PY, PX + BarW, PY + BillH, C_(240, 239, 235));
      Box(C, PX, PY + Round(BillH * (1 - V)), PX + BarW, PY + BillH, Col);
      if I = Best then
        begin
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.Brush.Style := bsClear;
          C.Rectangle(PX - 2, PY - 2, PX + BarW + 2, PY + BillH + 2);
          C.Pen.Width := 1;
        end;
      Say(C, PX, PY + BillH + 2, Format('%.0f 万', [S.RouteOf(I).Bill / 10000]), 9, CInk);
      Say(C, PX, PY + BillH + 16, Format('漏 %.0f%%', [S.RouteOf(I).Miss * 100]), 8, CMuted);
    end;
  Say(C, L, T + CellH * 6 + 28, '一 年 的 账（修边 0.06 元/件，漏修赔 3.20 元/件）',
    9, CInk, True);
end;

procedure TFlashForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 10, CInk);
end;

{ ---------------------------------------------------------------- events }

procedure TFlashForm.PaintPartPaint(Sender: TObject);
begin
  try
    if FFatal <> '' then
      DrawFault(PaintPart.Canvas, PaintPart.ClientWidth, PaintPart.ClientHeight, FFatal)
    else
      DrawPart(PaintPart.Canvas, PaintPart.ClientWidth, PaintPart.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPart.Canvas, PaintPart.ClientWidth,
        PaintPart.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TFlashForm.PaintHeatPaint(Sender: TObject);
begin
  try
    if FFatal <> '' then
      DrawFault(PaintHeat.Canvas, PaintHeat.ClientWidth, PaintHeat.ClientHeight, FFatal)
    else
      DrawHeat(PaintHeat.Canvas, PaintHeat.ClientWidth, PaintHeat.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintHeat.Canvas, PaintHeat.ClientWidth,
        PaintHeat.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TFlashForm.ComboPickChange(Sender: TObject);
begin
  { the scene is nil while FormCreate fills the list, see the unit header }
  if FScene = nil then Exit;
  if (ComboPick.ItemIndex >= 0) and (ComboPick.ItemIndex <= 5) then
    begin
      FSel := ComboPick.ItemIndex;
      PaintPart.Invalidate;
      UpdateStatus(Format('Z%d 真值 %.3f mm，五条路线 %s', [FSel + 1, FScene.TrueOf(FSel),
        Format('%.3f / %.3f / %.3f / %.3f / %.3f', [FScene.MeasOf(1, FSel),
        FScene.MeasOf(2, FSel), FScene.MeasOf(3, FSel), FScene.MeasOf(4, FSel),
        FScene.MeasOf(5, FSel)])]));
    end;
end;

procedure TFlashForm.BtnExportClick(Sender: TObject);
var
  Lst: TStringList;
  I, K: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('flash', '.csv');
  Lst := TStringList.Create;
  try
    Lst.Add('zone,truth_mm,R1,R2,R3,R4,R5');
    for K := 0 to 5 do
      Lst.Add(Format('Z%d,%.3f,%.3f,%.3f,%.3f,%.3f,%.3f', [K + 1, FScene.TrueOf(K),
        FScene.MeasOf(1, K), FScene.MeasOf(2, K), FScene.MeasOf(3, K),
        FScene.MeasOf(4, K), FScene.MeasOf(5, K)]));
    Lst.Add('');
    for I := 1 to 5 do
      Lst.Add(Format('%s,%s,%.4f,%.3f,%.0f,%.0f', [FScene.RouteOf(I).Key,
        FScene.RouteOf(I).Name, FScene.RouteOf(I).Mae, FScene.RouteOf(I).Miss,
        FScene.RouteOf(I).Ms, FScene.RouteOf(I).Bill]));
    DemoWriteCsv(Fn, Lst);
  finally
    Lst.Free;
  end;
  UpdateStatus('六个区已写到 CSV');
end;

procedure TFlashForm.BtnAboutClick(Sender: TObject);
var
  S: TFlashScene;
begin
  S := FScene;
  ShowMessage('演示 357 ／ 注塑飞边：这条边是本程序自己做的。上半是模压件本体（灰 70），'
    + 'y=140 是分型线，线下面一条飞边，厚度从 0.10 到 0.36 mm，按 40 px/mm 折算成'
    + '四到十四个像素，边缘按模压件的样子糊了 1.5 px。'
    + sLineBreak + sLineBreak
    + '因为边是自己做的，"真值"就不是估计值：每区括号的厚度就是答案。五条路线量的都是'
    + '同一件事——飞边在哪儿结束——但每个人看的位置不一样。'
    + sLineBreak + sLineBreak
    + Format('R1 全场一个 Otsu 门线（%d），把暗像素数一遍。门线落在飞边的软肩上，'
      + '所以它系统性地读窄：Z4 真值 0.256 mm，它读 %.3f。', [S.LevelOf(1), S.MeasOf(1, 3)])
    + sLineBreak + sLineBreak
    + Format('R2 有效宽度：把灰度按"材料占多少"折成面积再平均，'
      + '相当于承认边缘是渐变的。Z4 读 %.3f。', [S.MeasOf(2, 3)])
    + sLineBreak + sLineBreak
    + Format('R3 找最陡的那一级梯度，Z4 读 %.3f；R5 从分型线往下走，'
      + '走到灰度回到纸面就停，Z4 读 %.3f。这两条都落在软肩的外沿，最接近真值。',
      [S.MeasOf(3, 3), S.MeasOf(5, 3)])
    + sLineBreak + sLineBreak
    + Format('R4 半深内插，Z4 读 %.3f：内插把采样点之间的位置算出来了，'
      + '但半深本身就在软肩里面，所以还是窄。', [S.MeasOf(4, 3)])
    + sLineBreak + sLineBreak
    + Format('钱在哪：0.20 mm 以上必须修边。R1 把 Z4 读成 %.3f，低于线，'
      + '这件就漏修出厂了。按一年 %.0f 万件、修边 0.06 元、漏修赔 3.20 元算，'
      + 'R1 一年 %.0f 万，%s 一年 %.0f 万。选 %s，一年省 %.0f 万，每件 %.2f 元。',
      [S.MeasOf(1, 3), CfgParts / 10000, S.RouteOf(S.WorstRoute).Bill / 10000,
      S.RouteOf(S.BestRoute).Key, S.RouteOf(S.BestRoute).Bill / 10000,
      S.RouteOf(S.BestRoute).Key, S.GainPerYear / 10000, S.GainPerPart])
    + sLineBreak + sLineBreak
    + '这个 demo 想说的不是"梯度比门线好"。是：四到十四个像素的东西，'
    + '门线读窄的那 20% 正好跨过 0.20 mm 的验收线，于是"算法误差"变成了'
    + '"一批货要召回"。');
end;

procedure TFlashForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TFlashForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the part card, as in the Delphi source }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Max(600, PaintPart.ClientWidth);
    Bmp.Height := Max(420, PaintPart.ClientHeight);
    DrawPart(Bmp.Canvas, Bmp.Width, Bmp.Height);
    { the file must be a real png under its .png name, not a bmp } 
    Result := SaveBitmapAs(Bmp, AFileName);
  finally
    Bmp.Free;
  end;
end;

function TFlashForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TFlashForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TFlashForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TFlashForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPart.Invalidate;
  PaintHeat.Invalidate;
  PaintPart.Update;
  PaintHeat.Update;
end;

end.
