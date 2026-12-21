unit _341_QueueForm;

{

  Window for demo 341 - call centre roster (LCL).

  Ported from S:\Industry_Demo\_341_QueueStaff\_341_QueueForm.pas (VCL).

  Left card: the day as eight columns - arrivals as bars, the offered load as a
  line, and the desks of the roster you pick as a step.  Where the step falls
  under the load line the hour is red, and red at 13:00 means the demand is
  simply bigger than the room, not that the queue is long.

  Right card: the three rosters as eight cells each, the number in a cell being
  the desks that hour.  Cost, hours passed and abandoned calls sit under them.

      header
      KPI (peak / needed / daily cost / saved)
      +----------------------------+----------------------+
      | 8 columns + step line      | 3 rosters x 8 cells  |
      +----------------------------+----------------------+
      bottom: roster picker, export, about

  Port notes:
    * the drawing code is the source's, coordinate for coordinate; `Round`
      became `RndHalfUp` for both the arrival bars and the roster step, because
      Delphi's 32-bit backend rounds a .5 product away from zero out of an
      80-bit register while FPC on SSE stops on the tie (the 336/337 rule);
    * `Math.Max` is used for the preview size so no overload has to be picked;
    * `Lines.SaveToFile(name, TEncoding.UTF8)` has no FPC counterpart - the csv
      goes through `DemoWriteCsv`;
    * the picker takes its index in FormShow behind FSilent (defect #19).  The
      source opens on plan 2 (matched), which is the roster the whole card is
      arguing for, so the port opens there too and the sweep steps it to 0;
    * the source's unused `FOutDir` field is dropped.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _341_QueueScene;

type
  TQueueForm = class(TForm)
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
    FScene: TQueueScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FPlan: Integer;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawDay(const C: TCanvas; const W, H: Integer);
    procedure DrawRosters(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
    function PlanColor(const AIndex: Integer): TColor;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  QueueForm341: TQueueForm;

implementation

{$R *.lfm}

const
  { the step line is drawn on a 0..10 desk scale, so ten desks is full height }
  MaxAgents = 10;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

function RndHalfUp(const V: Double): Integer;
begin
  { round .5 away from zero; kept identical to the other demos so a bar edge
    lands on the same pixel as the Delphi build }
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

procedure TQueueForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('341 queue staffing');

  CDesk := C_(233, 236, 240);
  CCard := C_(255, 255, 255);
  CRule := C_(210, 215, 221);
  CInk := C_(28, 33, 40);
  CMuted := C_(110, 117, 126);
  CRed := C_(180, 56, 44);
  CGreen := C_(30, 108, 78);
  CBlue := C_(38, 74, 132);
  CAmber := C_(184, 126, 22);

  FScene := TQueueScene.Create;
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

  Caption := '341 排队排班 — 一个 13:00，决定了整张班表';
  LblTitle.Caption := '排 班 台';
  LblSub.Caption := '341 · 8 小时 · 呼入 30–90 通 · 通话 4 分钟 · 目标 80/20';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '负 荷 与 席 位';
  LblPhotoTag.Caption := '柱子是呼入量，折线是负荷，台阶是这套班表给的坐席';
  LblCheckTitle.Caption := '三 张 班 表';
  LblCheckTag.Caption := '每格写这一小时几个坐席，红格是撑不住的小时';

  LblPickCap.Caption := '看哪套班表';
  BtnExport.Caption := '导出三套班表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('日均 5 人（最便宜）');
  ComboPick.Items.Add('全天峰值 9 人（最保险）');
  ComboPick.Items.Add('逐时匹配（按小时给）');
  FPlan := 2;
end;

procedure TQueueForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TQueueForm.FormShow(Sender: TObject);
begin
  { A combo cannot take its index in FormCreate: in an LCL process that reaches
    the widget and dies with EOSError 6 (defect #19).  Index 2 is the matched
    roster, which is the state the source opens in. }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 2;
      FPlan := 2;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先看 13:00 那根柱子，再看台阶够不够高');
end;

procedure TQueueForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TQueueForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，八列与席位数按新高度换算');
  FReady := True;
end;

procedure TQueueForm.Layout;
var
  W: Integer;
begin
  { four KPI cells; the day chart takes 56 % because eight columns of bars and
    a step line have to fit beside the roster table }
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
  CardPhoto.Width := W * 56 div 100;
  if CardPhoto.Width < 460 then CardPhoto.Width := 460;
  if CardPhoto.Width > W - 400 then CardPhoto.Width := W - 400;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TQueueForm.UpdateKpi;
var
  S: TQueueScene;
begin
  S := FScene;
  Cap1.Caption := '峰 值';
  Val1.Caption := IntToStr(S.PeakArrivals) + ' 通';
  Det1.Caption := S.HourLabel(S.PeakIdx) + '，负荷 6.0 Erlang';

  Cap2.Caption := '峰 值 需 要';
  Val2.Caption := IntToStr(S.PeakAgents) + ' 人';
  Det2.Caption := '8 人只到 70%，过不了 80/20';

  Cap3.Caption := '日 均 方 案';
  Val3.Caption := FormatFloat('0', S.Plan(0).CostYuan) + ' 元';
  Det3.Caption := '最便宜，13:00 直接崩';

  Cap4.Caption := '匹 配 省 下';
  Val4.Caption := FormatFloat('0.0', S.SavePct) + '%';
  Det4.Caption := FormatFloat('0', S.SaveYuan) + ' 元，8 小时全达标';
end;

procedure TQueueForm.UpdateStatus(const ANote: string);
var
  S: TQueueScene;
  P: TPlan;
begin
  S := FScene;
  P := S.Plan(FPlan);
  LblStatus.Caption := Format('%s：%.0f 元 ／ 达标 %d 小时 ／ 过载 %d 小时 ／ 丢 %.0f 通 ｜ %s',
    [P.Name, P.CostYuan, P.PassHours, P.OverloadHours, P.Abandoned, ANote]);
end;

function TQueueForm.PlanColor(const AIndex: Integer): TColor;
begin
  case AIndex of
    0: Result := CAmber;
    1: Result := CBlue;
  else
    Result := CGreen;
  end;
end;

procedure TQueueForm.DrawDay(const C: TCanvas; const W, H: Integer);
var
  S: TQueueScene;
  I, L, T, B, ColW, X, Y, Yh, Ht: Integer;
  MaxArr, UnitY: Double;
  P: TPlan;
  Hr: THour;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  P := S.Plan(FPlan);

  Say(C, 14, 6, '一天的负荷，和这张班表给的坐席', 10, CInk, True);
  Say(C, 14, 26, '柱子：每小时候呼入；灰折线：负荷（Erlang）；色台阶：这套班表的人手',
    8, CMuted);

  L := 46;
  T := 58;
  B := H - 56;
  if B - T < 150 then B := T + 150;
  { the bars are on a fixed 0..100 calls scale so the 13:00 column reads as the
    outlier it is, whatever roster is picked }
  MaxArr := 100;
  UnitY := (B - T) / MaxArr;

  ColW := (W - L - 72) div 8;
  if ColW < 26 then ColW := 26;

  { red wash first, so the bars and the step draw on top of it }
  for I := 0 to 7 do
    begin
      Hr := S.Hour(I);
      X := L + I * ColW;
      if Hr.Overloaded then
        Box(C, X, T, X + ColW - 4, B, C_(246, 228, 224));
      Say(C, X + 2, B + 8, S.HourLabel(I), 7, CMuted);
      SayNum(C, X + ColW - 6, B + 22, FormatFloat('0', Hr.Needed) + '人', 7,
        C_(150, 156, 164));
    end;

  for I := 0 to 7 do
    begin
      Hr := S.Hour(I);
      X := L + I * ColW;
      Ht := RndHalfUp(Hr.Arrivals * UnitY);
      Box(C, X + 4, B - Ht, X + ColW - 12, B, C_(196, 202, 210));
      SayNum(C, X + ColW - 8, B - Ht - 14, FormatFloat('0', Hr.Arrivals), 7, CMuted);
    end;

  { the desks of the chosen roster, as a step: horizontal run per hour, then a
    vertical jump into the next hour }
  C.Pen.Color := PlanColor(FPlan);
  C.Pen.Width := 3;
  for I := 0 to 7 do
    begin
      X := L + I * ColW;
      Yh := B - RndHalfUp(S.Plan(FPlan).Agents[I] / MaxAgents * (B - T));
      if I = 0 then C.MoveTo(X, Yh) else
        begin
          C.LineTo(X, Yh);
        end;
      C.LineTo(X + ColW - 4, Yh);
    end;
  C.Pen.Width := 1;
  Say(C, L + 4, T - 2, Format('%s：%d 人', [P.Name, P.Agents[0]]), 7, PlanColor(FPlan), True);

  Seg(C, L, B, W - 60, B, CInk);
  Say(C, W - 56, B - 6, '坐席 0–10', 7, CMuted);

  C.Brush.Style := bsClear;
  Say(C, 14, H - 22, '13:00 那格的底是红的：需求 6.0 Erlang，比这张班表的人还多。',
    8, CRed, True);
end;

procedure TQueueForm.DrawRosters(const C: TCanvas; const W, H: Integer);
var
  S: TQueueScene;
  I, J, Y, CW, X: Integer;
  P: TPlan;
  A: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '三套班表，同一批呼入', 9, CInk, True);
  Say(C, 14, 24, '格子里这一小时几个人；写得下就写数字，撑不住的小时标红', 8, CMuted);

  CW := (W - 28) div 8;
  if CW < 30 then CW := 30;
  Y := 48;
  for I := 0 to 2 do
    begin
      P := S.Plan(I);
      Say(C, 14, Y, P.Name, 9, PlanColor(I), I = 2);
      SayNum(C, W - 14, Y, FormatFloat('0', P.CostYuan) + ' 元', 8, CInk, I = 2);
      Inc(Y, 18);
      for J := 0 to 7 do
        begin
          X := 14 + J * CW;
          A := P.Agents[J];
          { one spare desk is the green cell: the load is strictly below the
            head count, so the hour clears }
          if A >= S.Hour(J).Offered + 1 then
            Box(C, X + 1, Y, X + CW - 3, Y + 22, C_(226, 240, 232))
          else
            Box(C, X + 1, Y, X + CW - 3, Y + 22, C_(250, 226, 220));
          Say(C, X + 6, Y + 5, IntToStr(A), 9, CInk, True);
        end;
      Inc(Y, 26);
      Say(C, 14, Y, Format('达标 %d 小时 · 过载 %d 小时 · 丢 %.0f 通', [P.PassHours,
        P.OverloadHours, P.Abandoned]), 7, CMuted);
      Inc(Y, 34);
    end;

  Seg(C, 14, Y - 6, W - 14, Y - 6, CRule);
  Say(C, 14, Y + 2, '为什么 5 人的方案最便宜却不能用', 9, CInk, True);
  Say(C, 14, Y + 22, '5 人撑 3.3 Erlang 是舒服的，5 人撑 6.0 不是"慢"，是"永远清不完"：',
    8, CMuted);
  Say(C, 14, Y + 40, '队列长度线性增长，服务率恒为 0。过载和拥堵是两件事。', 8, CRed);
  if Y + 62 < H then
    Say(C, 14, H - 22, Format('逐时匹配 %.0f 元，比全天峰值省 %.0f%%（%.0f 元/天）。',
      [S.Plan(2).CostYuan, S.SavePct, S.SaveYuan]), 8, CGreen, True);
end;

procedure TQueueForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  { a paint handler that raises would leave a blank card and no explanation }
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TQueueForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawDay(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TQueueForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawRosters(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TQueueForm.ComboPickChange(Sender: TObject);
var
  P: TPlan;
begin
  { -1 only when the programme sets the index; the source falls back to the
    matched roster, which is what the card recommends }
  FPlan := ComboPick.ItemIndex;
  if FPlan < 0 then FPlan := 2;
  P := FScene.Plan(FPlan);
  PaintPhoto.Invalidate;
  UpdateStatus('台阶换了：' + IntToStr(P.OverloadHours) + ' 小时撑不住');
end;

procedure TQueueForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I, J: Integer;
  P: TPlan;
  Fn: string;
begin
  { eight hour rows carrying all three rosters side by side, then one summary
    row per roster }
  Fn := DemoOutFile('roster', '.csv');
  L := TStringList.Create;
  try
    L.Add('hour,arrivals,offered,needed,sl_pct_at5,temp_plan,peak_plan,matched_plan');
    for I := 0 to 7 do
      L.Add(Format('%s,%d,%.2f,%d,%.1f,%d,%d,%d', [FScene.HourLabel(I),
        FScene.Hour(I).Arrivals, FScene.Hour(I).Offered, FScene.Hour(I).Needed,
        FScene.Hour(I).SlPct, FScene.Plan(0).Agents[I], FScene.Plan(1).Agents[I],
        FScene.Plan(2).Agents[I]]));
    for J := 0 to 2 do
      begin
        P := FScene.Plan(J);
        L.Add(Format('%s,,,,,,cost=%.0f,pass=%d,over=%d,abandon=%.1f', [P.Name,
          P.CostYuan, P.PassHours, P.OverloadHours, P.Abandoned]));
      end;
    DemoWriteCsv(Fn, L);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TQueueForm.BtnAboutClick(Sender: TObject);
var
  S: TQueueScene;
begin
  S := FScene;
  ShowMessage('演示 341 ／ 排队排班：一个下午小时决定整张班表。'
    + sLineBreak + sLineBreak
    + '8 小时呼入 30 34 45 60 90 72 40 32，通话 4 分钟，目标 80/20，'
    + '一个坐席一小时 22 元，丢掉一通 15 元。'
    + sLineBreak + sLineBreak
    + Format('按日均 5 人排：%0.f 元最便宜，13:00 需求 6.0 Erlang 大于 5 个坐席，'
      + '这一小时不是"慢"，是永远清不完 —— 达标只有 %d 小时。',
      [S.Plan(0).CostYuan, S.Plan(0).PassHours])
    + sLineBreak + sLineBreak
    + Format('按峰值排 9 人：%.0f 元，8 小时全达标，可上午那几小时坐席在空转。'
      + '逐时匹配 %.0f 元，也全达标，省 %.0f%%。',
      [S.Plan(1).CostYuan, S.Plan(2).CostYuan, S.SavePct])
    + sLineBreak + sLineBreak
    + '真正的知识点是那条膝盖：8 个坐席只有 70%，9 个才过 80%。'
      + '再多一个坐席的钱，是买"清得完"，不是买"快一点"。');
end;

procedure TQueueForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TQueueForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the day chart alone, which is what the Delphi source captures }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(540, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(420, PaintPhoto.ClientHeight);
    DrawDay(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TQueueForm.SaveWindow(const AFileName: string): Boolean;
begin
  { a GDI BitBlt of an LCL window comes back black on this machine; the host
    helper draws the form into a bitmap through the widgetset instead }
  Result := CaptureForm(Self, AFileName);
end;

function TQueueForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TQueueForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TQueueForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
