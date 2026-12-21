unit _342_ParetoForm;

{

  Window for demo 342 - downtime Pareto (LCL).

  Ported from S:\Industry_Demo\_342_DowntimePareto\_342_ParetoForm.pas (VCL).

  Left card is the Pareto laid on its side: six horizontal bars sorted by the
  hours each cause took, the cumulative curve running down the right, and the
  80% line cutting it.  Switch the reading to hours per event and the order
  changes - the biggest total is not the worst single event.

  Right card carries the money and the repair ladder: what the month cost, what
  the first fix returns, what the second one adds.

      header
      KPI (hours / failures / cost / payback)
      +----------------------------+----------------------+
      | horizontal pareto + 80%    | money + ladder       |
      +----------------------------+----------------------+
      bottom: reading picker, export, about

  Port notes:
    * `Round` became `RndHalfUp` in four places - the bar ends, the cumulative
      curve, the 80 % ruler and the dashed segment length - for the 336/337
      reason: Delphi's 32-bit backend rounds a .5 product away from zero out of
      an 80-bit register, FPC on SSE takes the tie to even;
    * `Max(1, ...)` and `Max(3, ...)` are written `Math.Max` with both arguments
      of the same type, and `Max(Top1Save, Max(Top2Save, 1))` takes `1.0` so the
      Double overload is the only candidate;
    * `Lines.SaveToFile(name, TEncoding.UTF8)` has no FPC counterpart - the csv
      goes through `DemoWriteCsv`;
    * the picker takes its index in FormShow behind FSilent (defect #19); the
      source opens on the hours reading, so the sweep steps it to 1;
    * the source's unused `FOutDir` field is dropped.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _342_ParetoScene;

type
  TParetoForm = class(TForm)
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
    FScene: TParetoScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FPerEvent: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPareto(const C: TCanvas; const W, H: Integer);
    procedure DrawMoney(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  ParetoForm342: TParetoForm;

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
  { round .5 away from zero; the sign branch is kept even though every value
    here is positive, because the helper is shared with the other demos }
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

function PickStr(const ATest: Boolean; const AYes, ANo: string): string;
begin
  if ATest then Result := AYes else Result := ANo;
end;

procedure Dashed(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1);
var
  T, Len, Dx, Dy: Integer;
begin
  { a hand-rolled dash pattern rather than a pen style, so the 80 % ruler looks
    the same on both widgetsets }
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
      C.LineTo(X1 + Dx * Math.Min(T + 4, Len) div Len, Y1 + Dy * Math.Min(T + 4, Len) div Len);
      Inc(T, 9);
    end;
  C.Pen.Width := 1;
end;

procedure TParetoForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('342 downtime pareto');

  CDesk := C_(238, 235, 230);
  CCard := C_(255, 255, 255);
  CRule := C_(214, 210, 203);
  CInk := C_(34, 31, 28);
  CMuted := C_(118, 112, 104);
  CRed := C_(176, 54, 40);
  CGreen := C_(32, 106, 74);
  CBlue := C_(40, 74, 128);
  CAmber := C_(186, 128, 26);

  FScene := TParetoScene.Create;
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

  Caption := '342 停机帕累托 — 三项吃掉七成，平均修复 2 小时是句谎话';
  LblTitle.Caption := '停 机 帕 累 托';
  LblSub.Caption := '342 · 一个月 30 次停机 · 61.8 小时 · 每小时 3,200 元';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '六 根 柱 子';
  LblPhotoTag.Caption := '横着排：长度是小时，右侧曲线是累计，虚线是 80%';
  LblCheckTitle.Caption := '钱 跟 着 柱 子 走';
  LblCheckTag.Caption := '损失、维修报价、回本月数';

  LblPickCap.Caption := '按什么排';
  BtnExport.Caption := '导出原因表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('按停机小时（月度总量）');
  ComboPick.Items.Add('按每次时长（单次严重度）');
end;

procedure TParetoForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TParetoForm.FormShow(Sender: TObject);
begin
  { A combo cannot take its index in FormCreate: in an LCL process that reaches
    the widget and dies with EOSError 6 (defect #19).  Index 0 is the hours
    reading, which is the state the source opens in. }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
      FPerEvent := False;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先看前三根柱子到哪，再看最后那根有多短');
end;

procedure TParetoForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TParetoForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，柱长与累计曲线按新宽度换算');
  FReady := True;
end;

procedure TParetoForm.Layout;
var
  W: Integer;
begin
  { four KPI cells; the pareto takes 58 % of the body, and the right card is
    held at 380 px so the money ladder keeps its labels }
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
  if CardPhoto.Width < 500 then CardPhoto.Width := 500;
  if CardPhoto.Width > W - 380 then CardPhoto.Width := W - 380;
  if CardPhoto.Width < 320 then CardPhoto.Width := 320;
end;

procedure TParetoForm.UpdateKpi;
var
  S: TParetoScene;
begin
  S := FScene;
  Cap1.Caption := '停 机';
  Val1.Caption := FormatFloat('0.0', S.TotalHours) + ' 小时';
  Det1.Caption := IntToStr(S.TotalFails) + ' 次，平均每次 ' + FormatFloat('0.00', S.Mttr);

  Cap2.Caption := '前 三 项';
  Val2.Caption := FormatFloat('0.0', S.Cause(2).CumPct) + '%';
  Det2.Caption := '液压 + 电气 + 换模';

  Cap3.Caption := '损 失';
  Val3.Caption := FormatFloat('0', S.CostTotal / 10000) + ' 万';
  Det3.Caption := '每小时 3,200 元';

  Cap4.Caption := '修 液 压';
  Val4.Caption := FormatFloat('0.00', S.Pay1) + ' 月';
  Det4.Caption := '1.2 万投入，月省 ' + FormatFloat('0', S.Top1Save);
end;

procedure TParetoForm.UpdateStatus(const ANote: string);
var
  S: TParetoScene;
begin
  S := FScene;
  LblStatus.Caption := Format('%.1f 小时 ／ 前三 %.1f%% ／ 损失 %.0f 元 ／ 液压 %.2f 月回本 ｜ %s',
    [S.TotalHours, S.Cause(2).CumPct, S.CostTotal, S.Pay1, ANote]);
end;

procedure TParetoForm.DrawPareto(const C: TCanvas; const W, H: Integer);
var
  S: TParetoScene;
  I, J, L, T, R, B, RowH, X, Y, W2: Integer;
  MaxVal, Val, Cum: Double;
  Order: array [0 .. 5] of Integer;
  Tmp: Integer;
  Vals: array [0 .. 5] of Double;
  FmtStr: string;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  { the per-event reading needs two decimals to separate 2.05 from 2.06 }
  FmtStr := PickStr(FPerEvent, '0.00', '0.0');

  Say(C, 14, 6, '六项停机，按' + PickStr(FPerEvent, '每次时长', '月度小时') + '排', 10,
    CInk, True);
  if FPerEvent then
    Say(C, 14, 26, '单次最长的不是总量最大的那个：传动件一年没修，坏一次躺半天', 8, CMuted)
  else
    Say(C, 14, 26, '柱长＝小时，右侧折线＝累计占比，虚线 80%：四项过线', 8, CMuted);

  { the sort key is the reading, and the sorted index array keeps Cause(I)
    available for the labels - sorting the records themselves would reorder the
    cumulative curve away from the scene's own order }
  for I := 0 to 5 do
    begin
      Order[I] := I;
      if FPerEvent then
        Vals[I] := S.Cause(I).Hours / Math.Max(1, S.Cause(I).Fails)
      else
        Vals[I] := S.Cause(I).Hours;
    end;
  for I := 0 to 4 do
    for J := 0 to 4 - I do
      if Vals[Order[J]] < Vals[Order[J + 1]] then
        begin
          Tmp := Order[J];
          Order[J] := Order[J + 1];
          Order[J + 1] := Tmp;
        end;

  MaxVal := 0.01;
  for I := 0 to 5 do
    if Vals[I] > MaxVal then MaxVal := Vals[I];

  L := 86;
  T := 56;
  B := H - 52;
  if B - T < 150 then B := T + 150;
  R := W - 108;
  if R - L < 200 then R := L + 200;
  RowH := (B - T) div 6;

  for I := 0 to 5 do
    begin
      Y := T + I * RowH;
      Say(C, 8, Y + RowH div 2 - 8, S.Cause(Order[I]).Name, 8, CInk);
      { the top three carry the colour: they are the ones the 80 % line keeps }
      if I < 3 then
        Box(C, L, Y + 6, L + RndHalfUp((R - L) * Vals[Order[I]] / MaxVal), Y + RowH - 10, CRed)
      else
        Box(C, L, Y + 6, L + RndHalfUp((R - L) * Vals[Order[I]] / MaxVal), Y + RowH - 10,
          C_(178, 176, 170));
      SayNum(C, R - 4, Y + RowH div 2 - 8, FormatFloat(FmtStr, Vals[Order[I]]), 8, CInk, I < 3);
      Say(C, R + 6, Y + RowH div 2 - 7,
        Format('%d 次 · 单次最长 %.1f h', [S.Cause(Order[I]).Fails,
          S.Cause(Order[I]).Longest]), 7, CMuted);
    end;

  { cumulative curve, only meaningful when the reading is total hours }
  if not FPerEvent then
    begin
      Cum := 0;
      for I := 0 to 5 do
        begin
          Cum := Cum + S.Cause(I).Hours;
          Y := T + I * RowH + RowH div 2;
          X := R - 4 - RndHalfUp(96 * (1 - Cum / S.TotalHours));
          if I = 0 then C.MoveTo(X, Y) else C.LineTo(X, Y);
        end;
      W2 := R - 4 - RndHalfUp(96 * (1 - 0.8));
      Dashed(C, W2, T, W2, B, CAmber, 1);
      Say(C, W2 - 22, T - 2, '80%', 7, CAmber, True);
    end
  else
    begin
      W2 := R - 4;
      Seg(C, W2, T, W2, B, CRule);
    end;

  Seg(C, L, B, R, B, CInk);
  C.Brush.Style := bsClear;
  if FPerEvent then
    Say(C, 14, H - 22, '传动件只有 2 次，但每次 2.7 小时：这是"备件没到"，不是"人不行"。',
      8, CInk, True)
  else
    Say(C, 14, H - 22, '液压一项 18.5 小时；单次最长 6.5 小时，是平均值的 3 倍。', 8, CRed, True);
end;

procedure TParetoForm.DrawMoney(const C: TCanvas; const W, H: Integer);
var
  S: TParetoScene;
  I, Y, BarW, Fill: Integer;
  MaxSave: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '钱和维修顺序', 9, CInk, True);
  Say(C, 14, 24, '停机损失按小时线性摊，修理费一次性', 8, CMuted);

  Y := 48;
  BarW := W - 28;
  Say(C, 14, Y, '一个月停机损失', 8, CMuted);
  SayNum(C, W - 14, Y, FormatFloat('#,##0', S.CostTotal) + ' 元', 9, CRed, True);
  Box(C, 14, Y + 18, 14 + BarW, Y + 28, C_(238, 234, 226));
  Box(C, 14, Y + 18, 14 + BarW, Y + 28, CRed);

  Inc(Y, 46);
  Seg(C, 14, Y, W - 14, Y, CRule);
  Say(C, 14, Y + 6, '修一处，能省多少', 9, CInk, True);
  Inc(Y, 28);

  { both bars share the larger saving as their scale, so the second one looks
    as much longer as it is }
  MaxSave := Math.Max(S.Top1Save, Math.Max(S.Top2Save, 1.0));
  Say(C, 14, Y, '只修液压（12,000）', 8, CInk);
  SayNum(C, W - 14, Y, FormatFloat('0', S.Top1Save) + '/月 · ' + FormatFloat('0.00',
    S.Pay1) + ' 月', 8, CGreen, True);
  Box(C, 14, Y + 16, 14 + BarW, Y + 24, C_(238, 234, 226));
  Fill := RndHalfUp(BarW * S.Top1Save / MaxSave);
  Box(C, 14, Y + 16, 14 + Math.Max(3, Fill), Y + 24, CGreen);

  Inc(Y, 38);
  Say(C, 14, Y, '液压 + 电气（40,000）', 8, CInk);
  SayNum(C, W - 14, Y, FormatFloat('0', S.Top2Save) + '/月 · ' + FormatFloat('0.00',
    S.Pay2) + ' 月', 8, CBlue, True);
  Box(C, 14, Y + 16, 14 + BarW, Y + 24, C_(238, 234, 226));
  Fill := RndHalfUp(BarW * S.Top2Save / MaxSave);
  Box(C, 14, Y + 16, 14 + Math.Max(3, Fill), Y + 24, CBlue);

  Inc(Y, 42);
  Seg(C, 14, Y, W - 14, Y, CRule);
  Say(C, 14, Y + 6, '平均修复 2.06 小时是怎么骗人的', 9, CInk, True);
  Say(C, 14, Y + 26, '30 次里有一次 6.5 小时。均值把 6.5 摊成 0.2，', 8, CMuted);
  Say(C, 14, Y + 44, '于是"两次两小时"和"一次六小时"在报表里一模一样。', 8, CRed);

  Inc(Y, 66);
  if Y + 34 < H then
    begin
      Say(C, 14, Y, '预算该跟着柱子走：前三项吃掉 71.7% 的停机。', 8, CInk, True);
      Say(C, 14, Y + 18, '按人头分预算，等于给"其他"也买了一套备件。', 8, CMuted);
    end;
end;

procedure TParetoForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  { a paint handler that raises would leave a blank card and no explanation }
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TParetoForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPareto(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TParetoForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawMoney(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TParetoForm.ComboPickChange(Sender: TObject);
begin
  FPerEvent := ComboPick.ItemIndex = 1;
  PaintPhoto.Invalidate;
  if FPerEvent then
    UpdateStatus('按每次时长：传动件升到第一，它只有两次')
  else
    UpdateStatus('按月度小时：液压第一，前三项 71.7%');
end;

procedure TParetoForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  Fn: string;
begin
  { six causes in the scene's sorted order, then a total row that repeats the
    mean repair as the per-event figure }
  Fn := DemoOutFile('downtime', '.csv');
  L := TStringList.Create;
  try
    L.Add('cause,fails,hours,share_pct,cum_pct,longest_h,cost_yuan,per_event_h');
    for I := 0 to 5 do
      L.Add(Format('%s,%d,%.1f,%.2f,%.2f,%.1f,%.0f,%.2f', [FScene.Cause(I).Name,
        FScene.Cause(I).Fails, FScene.Cause(I).Hours, FScene.Cause(I).SharePct,
        FScene.Cause(I).CumPct, FScene.Cause(I).Longest, FScene.Cause(I).CostYuan,
        FScene.Cause(I).Hours / Math.Max(1, FScene.Cause(I).Fails)]));
    L.Add(Format('total,%d,%.1f,,,%.1f,%.0f,%.2f', [FScene.TotalFails,
      FScene.TotalHours, FScene.Mttr, FScene.CostTotal, FScene.Mttr]));
    DemoWriteCsv(Fn, L);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TParetoForm.BtnAboutClick(Sender: TObject);
var
  S: TParetoScene;
begin
  S := FScene;
  ShowMessage('演示 342 ／ 停机帕累托：一个月 30 次停机，61.8 小时。'
    + sLineBreak + sLineBreak
    + '按小时排：液压 18.5、电气 14.2、换模 11.6、气路 8.3、传动 5.4、其他 3.8。'
    + '前三项 71.7%，四项到 80%。'
    + sLineBreak + sLineBreak
    + Format('平均修复 %.2f 小时听起来没事，可液压有一次跑了 6.5 小时 —— '
      + '是均值的 3 倍。均值把一次灾难摊成 30 份，于是报表上看不见灾难。',
      [S.Mttr])
    + sLineBreak + sLineBreak
    + Format('钱：%.0f 小时 × 3,200 = %.0f 元/月。修液压 1.2 万，月省 %.0f，'
      + '%.2f 个月回本；再加电气 2.8 万，%.2f 个月回本。',
      [S.TotalHours, S.CostTotal, S.Top1Save, S.Pay1, S.Pay2])
    + sLineBreak + sLineBreak
    + '结论：维修预算按柱子分，不按人头分。'
      + '按人头分，等于给"其他"那 3.8 小时也配一套备件。');
end;

procedure TParetoForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TParetoForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the pareto alone, which is what the Delphi source captures }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(560, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(430, PaintPhoto.ClientHeight);
    DrawPareto(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TParetoForm.SaveWindow(const AFileName: string): Boolean;
begin
  { a GDI BitBlt of an LCL window comes back black on this machine; the host
    helper draws the form into a bitmap through the widgetset instead }
  Result := CaptureForm(Self, AFileName);
end;

function TParetoForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TParetoForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TParetoForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
