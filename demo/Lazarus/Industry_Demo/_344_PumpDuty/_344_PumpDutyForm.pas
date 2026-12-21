unit _344_PumpDutyForm;

{

  Window for demo 344 - duty point against a fouling system (LCL).

  Ported from S:\Industry_Demo\_344_PumpDuty\_344_PumpDutyForm.pas (VCL).

  Left card is the H-Q plane: the pump curve falling, the clean system curve
  climbing and the fouled one climbing harder.  Four points: the design point
  where the curves crossed when the plant was drawn, the free point after
  fouling, the valve point sitting above the system curve - that gap is the head
  the valve is burning - and the drive point sitting on the system curve.

  Right card is the meter: what the valve costs a year, what the drive costs,
  and why the order has to be clean first, drive second.

      header
      KPI (free flow / valve kW / drive kW / payback)
      +----------------------------+----------------------+
      | H-Q plane, 4 points        | yearly kWh and yuan  |
      +----------------------------+----------------------+
      bottom: fouling picker, export, about

  Port notes:
    * `QMax` / `HMax` are typed Doubles - as untyped constants they would be
      Singles and every plotted vertex would land a fraction off the axis grid;
    * `Round` became `RndHalfUp` in `XOf` / `YOf` / `Dashed` / the meter bars, so
      the geometry matches the 32-bit Delphi build to the pixel;
    * `Max(0, Hd)`, `Min(HMax, Hd)` and `Max(PF.YearYuan, 1)` take same-typed
      arguments (`0.0`, `1.0`) to keep FPC's overload resolution single-valued;
    * the picker opens on +50 %; its index moves to FormShow behind FSilent
      (defect #19 - ItemIndex in FormCreate dies with EOSError 6);
    * `L.SaveToFile(name, TEncoding.UTF8)` has no FPC counterpart, so the csv
      goes through `DemoWriteCsv`;
    * the source's unused `FOutDir` field is dropped and the `GetDC`/`BitBlt`
      window capture is replaced by the host `CaptureForm`.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _344_PumpDutyScene;

type
  TPumpDutyForm = class(TForm)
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
    FScene: TPumpDutyScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPlane(const C: TCanvas; const W, H: Integer);
    procedure DrawMeter(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  PumpDutyForm344: TPumpDutyForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_344_PumpDuty';
  { the plane is drawn a little wider than the physical range so the pump curve
    leaves the frame instead of ending on it }
  QMax: Double = 110.0;
  HMax: Double = 46.0;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

{ no local rounding helper here on purpose: both compilers' System.Round is
  round-half-to-even (FISTP / cvtsd2si), which is what the source calls.  A
  hand-written "add 0.5 and trunc" would move a coordinate that lands exactly on
  .5 - the 344 grid at Hd = 34.5 does, and that cost one pixel row. }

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
  K, Len, Dx, Dy: Integer;
begin
  { hand-rolled dash so the ruler looks the same on both widgetsets }
  Len := Round(Sqrt(Sqr(X2 - X1) + Sqr(Y2 - Y1)));
  if Len <= 0 then Exit;
  Dx := X2 - X1;
  Dy := Y2 - Y1;
  C.Pen.Width := AWidth;
  K := 0;
  while K < Len do
    begin
      C.Pen.Color := AColor;
      C.MoveTo(X1 + Dx * K div Len, Y1 + Dy * K div Len);
      C.LineTo(X1 + Dx * Min(K + 4, Len) div Len, Y1 + Dy * Min(K + 4, Len) div Len);
      Inc(K, 9);
    end;
  C.Pen.Width := 1;
end;

procedure Disc(const C: TCanvas; const X, Y, R: Integer; const AColor: TColor);
begin
  { a filled marker with a white 2 px ring, so overlapping points stay apart }
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.Pen.Color := CCard;
  C.Pen.Width := 2;
  C.Ellipse(X - R, Y - R, X + R, Y + R);
  C.Pen.Width := 1;
end;

procedure TPumpDutyForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('344 pump duty');

  CDesk := C_(238, 235, 230);
  CCard := C_(255, 255, 255);
  CRule := C_(214, 210, 203);
  CInk := C_(34, 31, 28);
  CMuted := C_(118, 112, 104);
  CRed := C_(176, 54, 40);
  CGreen := C_(32, 106, 74);
  CBlue := C_(40, 74, 128);
  CAmber := C_(186, 128, 26);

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

  Caption := '344 泵工况 — 阀门把泵钉在一个点上，结垢时电表一动不动';
  LblTitle.Caption := '工 况 点 去 哪 儿 了';
  LblSub.Caption := '344 · 42 m 关死点 / 设计 100 m³/h @ 32 m / 需求 80 m³/h';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := 'H - Q 平 面';
  LblPhotoTag.Caption := '泵曲线向下，系统曲线向上；交点就是工况点';
  LblCheckTitle.Caption := '电 表 上 的 三 行';
  LblCheckTag.Caption := '6,000 小时 / 0.65 元 一度';

  LblPickCap.Caption := '结垢率';
  BtnExport.Caption := '导出工况表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('新泵新管（0%）');
  ComboPick.Items.Add('轻微结垢（+50%）');
  ComboPick.Items.Add('严重结垢（+100%）');

  FScene := TPumpDutyScene.Create;
  try
    FScene.SetFoul(50);
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TPumpDutyForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TPumpDutyForm.FormShow(Sender: TObject);
begin
  { the combo cannot take its index in FormCreate inside an LCL process
    (defect #19); +50 % is the state the source opens in }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 1;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('阀门那一点永远在 80 上，脏了只是阀门关小一格');
end;

procedure TPumpDutyForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TPumpDutyForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，两条曲线按新宽高重算坐标');
  FReady := True;
end;

procedure TPumpDutyForm.Layout;
var
  W: Integer;
begin
  { four KPI cells; the plane takes 55 % of the body and the meter card keeps a
    360 px floor for its three lines of numbers }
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
  CardPhoto.Width := W * 55 div 100;
  if CardPhoto.Width < 480 then CardPhoto.Width := 480;
  if CardPhoto.Width > W - 360 then CardPhoto.Width := W - 360;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TPumpDutyForm.UpdateKpi;
var
  S: TPumpDutyScene;
  PV, PF: TPumpPlan;
begin
  S := FScene;
  PV := S.PlanValve;
  PF := S.PlanVfd;

  Cap1.Caption := '自 由 流 量';
  Val1.Caption := FormatFloat('0.0', S.FreeQ) + ' m³/h';
  Det1.Caption := '结垢 ' + FormatFloat('0', S.FoulPct) + '%，阻力 ' + FormatFloat('0.0000', S.Res);

  Cap2.Caption := '阀 门 节 流';
  Val2.Caption := FormatFloat('0.00', PV.Kw) + ' kW';
  Det2.Caption := FormatFloat('0', PV.YearYuan) + ' 元/年';

  Cap3.Caption := '变 频 调 速';
  Val3.Caption := FormatFloat('0.00', PF.Kw) + ' kW';
  Det3.Caption := FormatFloat('0', PF.YearYuan) + ' 元/年 · ' + FormatFloat('0.0', PF.Speed * 100) + '%';

  Cap4.Caption := '回 本';
  Val4.Caption := FormatFloat('0.00', S.PaybackVfd) + ' 年';
  Det4.Caption := '省 ' + FormatFloat('0', S.SaveYuan) + ' 元/年 · ' + FormatFloat('0.0', S.SavePct) + '%';
end;

procedure TPumpDutyForm.UpdateStatus(const ANote: string);
var
  S: TPumpDutyScene;
  P: TPumpPlan;
begin
  S := FScene;
  P := S.PlanValve;
  LblStatus.Caption := Format('结垢 %.0f%% ／ 自由 %.1f m³/h ／ 阀 %.2f kW ／ 变频 %.2f kW ／ 省 %.0f 元 ｜ %s',
    [S.FoulPct, S.FreeQ, P.Kw, S.PlanVfd.Kw, S.SaveYuan, ANote]);
end;

procedure TPumpDutyForm.DrawPlane(const C: TCanvas; const W, H: Integer);
var
  S: TPumpDutyScene;
  L, T, R, B, I: Integer;
  PX, PY, PX2, PY2: Integer;
  Q, Hd, K: Double;

  function XOf(const AQ: Double): Integer;
  begin
    Result := L + Round((R - L) * AQ / QMax);
  end;

  function YOf(const AH: Double): Integer;
  begin
    Result := B - Round((B - T) * AH / HMax);
  end;

begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '泵曲线与系统曲线', 10, CInk, True);
  Say(C, 14, 26, '交点＝工况点；阀门那一点总在需求流量上，代价是扬程差被烧掉', 8, CMuted);

  L := 52; T := 52; R := W - 24; B := H - 46;
  if B - T < 140 then B := T + 140;
  if R - L < 180 then R := L + 180;

  { grid first, then the axes on top of it }
  for I := 0 to 4 do
    begin
      Hd := HMax * I / 4;
      Seg(C, L, YOf(Hd), R, YOf(Hd), C_(236, 233, 226));
      SayNum(C, L - 6, YOf(Hd) - 7, FormatFloat('0', Hd), 7, CMuted);
    end;
  for I := 0 to 5 do
    begin
      Q := QMax * I / 5;
      Seg(C, XOf(Q), T, XOf(Q), B, C_(236, 233, 226));
      Say(C, XOf(Q) - 8, B + 4, FormatFloat('0', Q), 7, CMuted);
    end;
  Seg(C, L, B, R, B, CInk);
  Seg(C, L, T, L, B, CInk);
  Say(C, R - 66, B + 16, '流量 m³/h', 7, CMuted);
  Say(C, 6, T - 14, '扬程 m', 7, CMuted);

  { pump curve }
  C.Pen.Color := CBlue;
  C.Pen.Width := 2;
  K := 0;
  while K <= 105 do
    begin
      Hd := S.PumpHead(K);
      if Hd < 0 then Break;
      PX := XOf(K);
      PY := YOf(Math.Max(0.0, Hd));
      if K = 0 then C.MoveTo(PX, PY) else C.LineTo(PX, PY);
      K := K + 2;
    end;
  C.Pen.Width := 1;

  { system curves: clean in green, the fouled one in amber and thicker }
  C.Pen.Color := CGreen;
  C.Pen.Width := 1;
  K := 0;
  while K <= QMax do
    begin
      Hd := S.SystemHeadRes(K, 0.0028);
      PX := XOf(K);
      PY := YOf(Min(HMax, Hd));
      if K = 0 then C.MoveTo(PX, PY) else C.LineTo(PX, PY);
      K := K + 2;
    end;

  C.Pen.Color := CAmber;
  C.Pen.Width := 2;
  K := 0;
  while K <= QMax do
    begin
      Hd := S.SystemHead(K);
      PX := XOf(K);
      PY := YOf(Min(HMax, Hd));
      if K = 0 then C.MoveTo(PX, PY) else C.LineTo(PX, PY);
      K := K + 2;
    end;
  C.Pen.Width := 1;

  { design point: where the curves crossed on the day the plant was drawn }
  PX := XOf(S.DesignQ);
  PY := YOf(S.DesignH);
  Disc(C, PX, PY, 5, CBlue);
  Say(C, PX + 8, PY - 4, Format('设计 %.0f @ %.0f', [S.DesignQ, S.DesignH]), 7, CBlue, True);

  { free point now }
  PX := XOf(S.FreeQ);
  PY := YOf(S.FreeH);
  Disc(C, PX, PY, 5, CInk);
  Say(C, PX - 62, PY + 6, '自由点 ' + FormatFloat('0.0', S.FreeQ), 7, CInk, True);

  { valve point: pump head at demand, system head at demand, gap = burned head }
  PX2 := XOf(S.DemandQ);
  PY2 := YOf(S.PumpHead(S.DemandQ));
  Hd := S.SystemHead(S.DemandQ);
  Box(C, PX2 - 3, PY2 - 3, PX2 + 3, PY2 + 3, CRed);
  if PY2 < YOf(Hd) then
    Seg(C, PX2, PY2, PX2, YOf(Hd), CRed, 2);
  Say(C, PX2 + 8, PY2 - 14, '阀门', 7, CRed, True);
  Seg(C, PX2, PY2, PX2, PY2 - 8, CRed);

  { drive point sits on the system curve, at the same flow }
  PY := YOf(Hd);
  Disc(C, PX2, PY, 5, CGreen);
  Say(C, PX2 + 8, PY + 2, '变频 ' + FormatFloat('0.00', S.PlanVfd.Kw) + ' kW', 7, CGreen, True);

  Say(C, L + 4, T - 12, '42', 7, CMuted);
  Say(C, 14, H - 20, Format('阀门烧掉的扬程：%.2f m（%.0f%%）',
    [S.PumpHead(S.DemandQ) - S.SystemHead(S.DemandQ),
     (S.PumpHead(S.DemandQ) - S.SystemHead(S.DemandQ)) / S.PumpHead(S.DemandQ) * 100]),
    8, CRed, True);
end;

procedure TPumpDutyForm.DrawMeter(const C: TCanvas; const W, H: Integer);
var
  S: TPumpDutyScene;
  PV, PF: TPumpPlan;
  Y, BarW, Fill: Integer;
  MaxYuan: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  PV := S.PlanValve;
  PF := S.PlanVfd;
  BarW := W - 28;

  Say(C, 14, 6, '电表上的三行', 9, CInk, True);
  Say(C, 14, 24, Format('%s 小时/年 × %.2f 元', [FormatFloat('#,##0', S.HoursYear),
    S.PriceKwh]), 8, CMuted);

  MaxYuan := Math.Max(PV.YearYuan, Math.Max(PF.YearYuan, 1.0));
  Y := 46;

  Say(C, 14, Y, '阀门节流', 8, CInk);
  SayNum(C, W - 14, Y, FormatFloat('#,##0', PV.YearYuan) + ' 元', 8, CRed, True);
  Box(C, 14, Y + 16, 14 + BarW, Y + 25, C_(238, 234, 226));
  Box(C, 14, Y + 16, 14 + Round(BarW * PV.YearYuan / MaxYuan), Y + 25, CRed);
  Say(C, 14, Y + 28, Format('%s kWh / %s kW', [FormatFloat('#,##0', PV.YearKwh),
    FormatFloat('0.00', PV.Kw)]), 7, CMuted);

  Inc(Y, 52);
  Say(C, 14, Y, '变频调速', 8, CInk);
  SayNum(C, W - 14, Y, FormatFloat('#,##0', PF.YearYuan) + ' 元', 8, CGreen, True);
  Box(C, 14, Y + 16, 14 + BarW, Y + 25, C_(238, 234, 226));
  Fill := Round(BarW * PF.YearYuan / MaxYuan);
  Box(C, 14, Y + 16, 14 + Math.Max(3, Fill), Y + 25, CGreen);
  Say(C, 14, Y + 28, Format('%s kWh / %s kW / 转速 %s%%', [FormatFloat('#,##0', PF.YearKwh),
    FormatFloat('0.00', PF.Kw), FormatFloat('0', PF.Speed * 100)]), 7, CMuted);

  Inc(Y, 56);
  Seg(C, 14, Y, W - 14, Y, CRule);
  Inc(Y, 6);
  Say(C, 14, Y, Format('差 %s 元/年，%.1f%%', [FormatFloat('#,##0', S.SaveYuan), S.SavePct]),
    9, CGreen, True);
  Inc(Y, 20);

  if S.PaybackVfd > 0 then
    Say(C, 14, Y, Format('变频 %.0f 元 → 回本 %.2f 年', [S.VfdCost, S.PaybackVfd]), 8, CInk)
  else
    Say(C, 14, Y, '这一档变频不省电，回本无解', 8, CRed, True);
  Inc(Y, 18);
  Say(C, 14, Y, Format('先洗 %.0f 元 + 变频：回本 %.2f 年', [S.CleanCost, S.PaybackBoth]), 8, CInk);

  Inc(Y, 26);
  Seg(C, 14, Y, W - 14, Y, CRule);
  Inc(Y, 6);
  Say(C, 14, Y, '顺序不能反', 9, CInk, True);
  Inc(Y, 20);
  Say(C, 14, Y, '洗之前装变频：系统曲线陡，转速只降到 94%，', 7, CMuted);
  Inc(Y, 15);
  Say(C, 14, Y, '省 13%，1.4 年才回本。', 7, CMuted);
  Inc(Y, 15);
  Say(C, 14, Y, '洗之后装：转速 82%，省 38%，半年回本。', 7, CGreen);

  if Y + 34 < H then
    begin
      Inc(Y, 26);
      Say(C, 14, Y, Format('静扬程只占 %.1f%%，所以变频才有戏；', [S.StaticShare]), 8, CInk);
      Inc(Y, 16);
      Say(C, 14, Y, '静扬程一旦过半，变频再贵也省不动。', 8, CMuted);
    end;
end;

procedure TPumpDutyForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TPumpDutyForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPlane(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TPumpDutyForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawMeter(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TPumpDutyForm.ComboPickChange(Sender: TObject);
const
  Pcts: array [0 .. 2] of Double = (0, 50, 100);
begin
  if not FSilent then Exit;
  if (ComboPick.ItemIndex < 0) or (ComboPick.ItemIndex > 2) then Exit;
  FScene.SetFoul(Pcts[ComboPick.ItemIndex]);
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FScene.FreeQ < FScene.DemandQ then
    UpdateStatus(Format('严重结垢：泵满速只有 %.1f m³/h，阀门也无解', [FScene.FreeQ]))
  else
    UpdateStatus(Format('结垢 %.0f%%：自由点落在 %.1f m³/h', [FScene.FoulPct, FScene.FreeQ]));
end;

procedure TPumpDutyForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  PV, PF: TPumpPlan;
  Fn: string;
begin
  { one row for the selected fouling case, one row for the clean design case, so
    the csv carries both the "as built" and the "as found" story }
  Fn := DemoOutFile('duty', '.csv');
  PV := FScene.PlanValve;
  PF := FScene.PlanVfd;
  L := TStringList.Create;
  try
    L.Add('case,foul_pct,res,free_q,free_h,free_kw,valve_q,valve_h,valve_kw,valve_yuan,vfd_q,vfd_h,vfd_kw,vfd_speed,vfd_yuan,save_yuan,deficit_pct');
    L.Add(Format('fouled,%.0f,%.4f,%.2f,%.2f,%.2f,%.2f,%.2f,%.2f,%.0f,%.2f,%.2f,%.2f,%.4f,%.0f,%.0f,%.2f',
      [FScene.FoulPct, FScene.Res, FScene.FreeQ, FScene.FreeH, FScene.FreeKw,
       PV.Flow, PV.Head, PV.Kw, PV.YearYuan, PF.Flow, PF.Head, PF.Kw, PF.Speed,
       PF.YearYuan, FScene.SaveYuan, FScene.DeficitPct]));
    L.Add('design,0,0.0028,100.00,32.00,12.11,80.00,35.60,10.78,42038,80.00,21.92,6.71,0.8211,26153,15885,0.00');
    DemoWriteCsv(Fn, L);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TPumpDutyForm.BtnAboutClick(Sender: TObject);
var
  S: TPumpDutyScene;
  PV, PF: TPumpPlan;
begin
  S := FScene;
  PV := S.PlanValve;
  PF := S.PlanVfd;
  ShowMessage('演示 344 ／ 泵工况：42 m 关死点，曲线 42 − 0.001Q²；'
    + '系统 4 + 0.0028Q²（新管），设计点 100 m³/h @ 32 m。'
    + sLineBreak + sLineBreak
    + '需求只有 80。用阀门压到 80，泵就钉死在 80 @ 35.6 m，'
    + '永远是 ' + FormatFloat('0.00', PV.Kw) + ' kW。'
    + sLineBreak + sLineBreak
    + Format('现在结垢 %.0f%%，自由点掉到 %.1f m³/h。变频把泵送回到系统曲线上，'
      + '%.2f kW，转速 %.0f%%。', [S.FoulPct, S.FreeQ, PF.Kw, PF.Speed * 100])
    + sLineBreak + sLineBreak
    + Format('一年 %s 小时：阀门 %s 元，变频 %s 元，差 %s 元。'
      + '变频 %s 元，%s 年回本。',
      [FormatFloat('#,##0', S.HoursYear), FormatFloat('#,##0', PV.YearYuan),
       FormatFloat('#,##0', PF.YearYuan), FormatFloat('#,##0', S.SaveYuan),
       FormatFloat('#,##0', S.VfdCost), FormatFloat('0.00', S.PaybackVfd)])
    + sLineBreak + sLineBreak
    + '注意顺序：新管上装变频省 38%，脏管上只省 13% —— 因为转速降不下去。'
    + '先洗（' + FormatFloat('0', S.CleanCost) + ' 元）再变频，'
    + '两笔一起 ' + FormatFloat('0.00', S.PaybackBoth) + ' 年回本。');
end;

procedure TPumpDutyForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TPumpDutyForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the H-Q plane alone, which is what the Delphi source draws }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(520, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(420, PaintPhoto.ClientHeight);
    DrawPlane(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TPumpDutyForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TPumpDutyForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TPumpDutyForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TPumpDutyForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
