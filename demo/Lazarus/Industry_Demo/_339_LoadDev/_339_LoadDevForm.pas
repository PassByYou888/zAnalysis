unit _339_LoadDevForm;

{

  Window for demo 339 - load deviation (LCL).

  Ported from S:\Industry_Demo\_339_LoadDev\_339_LoadDevForm.pas.

  Left card is seven diverging stacked columns: a zero line across the middle,
  the five causes stacked up when they push load higher and down when they pull
  it lower, and a black tick for each day's net.  Reading it is the whole point -
  every day's net is short and the stacks on either side are not.

  Right card ranks the causes by how far they moved the week either way, then
  puts the two reserve numbers side by side and says what fixing the calendar
  alone would do.

      header
      KPI (net / gross / biggest cause / reserve factor)
      +----------------------------+-----------------------+
      | 7 diverging stacked cols   | cause bars + reserve  |
      +----------------------------+-----------------------+
      bottom: view picker, export, about

  Port notes:
    * the drawing code is the source's, coordinate for coordinate, so the
      preview can be compared pixel for pixel;
    * `ScaleMax` is a typed Double constant and every coordinate goes through
      `RndHalfUp` (round .5 away from zero, sign branch included) - the two
      rules the 336/337 pair established;
    * `Max(1, S.ReserveGrossYuan)` is written `Math.Max(1.0, ...)`: an Integer
      literal next to a Double leaves FPC unable to pick the overload;
    * `Lines.SaveToFile(name, TEncoding.UTF8)` has no FPC counterpart, so the csv
      goes through `DemoWriteCsv`;
    * the picker takes its index in FormShow behind FSilent (defect #19); the
      source sets index 0 and `FCauses := True` in FormCreate, and the port keeps
      that opening state - stacked causes, not the net-only view;
    * the source assigns `LblCheckTitle.Caption` twice in a row; the port keeps
      one assignment, which is the same picture;
    * `FormClose` writes `<exe>_screen.png`, so the click sweep has a picture of
      its last state.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _339_LoadDevScene;

type
  TLoadDevForm = class(TForm)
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
    FScene: TLoadDevScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FCauses: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawWeek(const C: TCanvas; const W, H: Integer);
    procedure DrawCauses(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
    function CauseColor(const AIndex: Integer): TColor;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  LoadDevForm339: TLoadDevForm;

implementation

{$R *.lfm}

const
  { typed on purpose: an untyped real constant is a Single on FPC, and the stack
    heights below would then be computed at 7 digits }
  ScaleMax: Double = 50.0;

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
    the tie and takes the half-to-even branch; the sign branch matters because a
    negative cause is stacked below the zero line. }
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

procedure TLoadDevForm.FormCreate(Sender: TObject);
begin
  { the evidence log starts with the window, so a run that dies still leaves the
    last stage it reached }
  EvidenceBegin('339 load deviation');

  CDesk := C_(236, 233, 228);
  CCard := C_(255, 255, 255);
  CRule := C_(214, 210, 204);
  CInk := C_(32, 30, 28);
  CMuted := C_(118, 112, 106);
  CRed := C_(178, 62, 44);
  CGreen := C_(40, 110, 74);
  CBlue := C_(44, 76, 130);
  CAmber := C_(188, 132, 28);

  FScene := TLoadDevScene.Create;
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

  Caption := '339 负荷偏差 — 一周只差 41 万度，可它是由 243 万度凑出来的';
  LblTitle.Caption := '负 荷 偏 差';
  LblSub.Caption := '339 · 7 天 · 5 个原因 · 净额 −41 万 kWh · 毛额 243 万 kWh';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '零 线 上 下';
  LblPhotoTag.Caption := '五种原因分开堆，向上推高负荷，向下拉低；黑杠是当天净额';
  LblCheckTitle.Caption := '谁 在 动';
  LblCheckTag.Caption := '按绝对值排的原因，下面是两份备货';

  LblPickCap.Caption := '怎么看';
  BtnExport.Caption := '导出七天五因';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('按原因堆叠（看毛额）');
  ComboPick.Items.Add('只看净额（看报表口径）');
end;

procedure TLoadDevForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TLoadDevForm.FormShow(Sender: TObject);
begin
  { A combo cannot take its index in FormCreate: in an LCL process that reaches
    the widget and dies with EOSError 6 (defect #19).  Index 0 means "stacked by
    cause", which is the state the source opens in (`FCauses := True`). }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
      FCauses := True;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先看每天的净额有多小，再看两边的堆有多高');
end;

procedure TLoadDevForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { closing leaves the same evidence a --shot run leaves; the click sweep can
    only be stopped by closing the window, so this is its last picture }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TLoadDevForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TLoadDevForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，零线与柱宽按新尺寸重算');
  FReady := True;
end;

procedure TLoadDevForm.Layout;
var
  W: Integer;
begin
  { four KPI cells share the strip; the stacked-column card takes 60 % of the
    body because a diverging stack needs width, not height }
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
  if CardPhoto.Width < 500 then CardPhoto.Width := 500;
  if CardPhoto.Width > W - 360 then CardPhoto.Width := W - 360;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TLoadDevForm.UpdateKpi;
var
  S: TLoadDevScene;
begin
  S := FScene;
  Cap1.Caption := '净 偏 差';
  Val1.Caption := FormatFloat('0', S.NetWan) + ' 万';
  Det1.Caption := '报表就写到这里为止';

  Cap2.Caption := '毛 偏 差';
  Val2.Caption := FormatFloat('0', S.AbsCauseWan) + ' 万';
  Det2.Caption := '五个原因各自的绝对值';

  Cap3.Caption := '最 大 一 项';
  Val3.Caption := S.CauseName(1);
  Det3.Caption := '±84 万，占 ' + FormatFloat('0.0', S.CauseShare(1)) + '%';

  Cap4.Caption := '备 货 差';
  Val4.Caption := FormatFloat('0.0', S.UnderFactor) + ' 倍';
  Det4.Caption := '1,230 对 7,290 元/周';
end;

procedure TLoadDevForm.UpdateStatus(const ANote: string);
var
  S: TLoadDevScene;
begin
  S := FScene;
  LblStatus.Caption := Format('净 %.0f 万 ／ 毛 %.0f 万 ／ 日历 %.0f 万 ／ 备货 %.0f 对 %.0f 元 ｜ %s',
    [S.NetWan, S.AbsCauseWan, S.CauseAbs(1), S.ReserveNetYuan, S.ReserveGrossYuan, ANote]);
end;

function TLoadDevForm.CauseColor(const AIndex: Integer): TColor;
begin
  case AIndex of
    0: Result := CRed;
    1: Result := CAmber;
    2: Result := CBlue;
    3: Result := CGreen;
  else
    Result := C_(140, 146, 152);
  end;
end;

procedure TLoadDevForm.DrawWeek(const C: TCanvas; const W, H: Integer);
var
  S: TLoadDevScene;
  I, J, L, T, B, ZeroY, ColW, X, Y, Ht, R: Integer;
  PosSum, NegSum, Scale: Double;
  D: TLoadDay;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '七天，五种原因，一条零线', 10, CInk, True);
  if FCauses then
    Say(C, 14, 26, '向上是推高负荷，向下是拉低；黑杠是当天净额 —— 每根黑杠都很短', 8, CMuted)
  else
    Say(C, 14, 26, '换成报表口径：只画净额，于是七天看起来风平浪静', 8, CMuted);

  L := 52; T := 54; B := H - 54;
  if B - T < 160 then B := T + 160;
  R := W - 96;
  if R - L < 240 then R := L + 240;

  ZeroY := (T + B) div 2;
  { the scale is pinned to +-50 wan, so a week that moved 46 reads as tall and
    one that moved 2 reads as flat; rescaling per week would hide the point }
  Scale := (B - T) / 2 / ScaleMax;

  Seg(C, L, ZeroY, R, ZeroY, CInk, 1);
  Say(C, L - 32, ZeroY - 7, '0', 7, CMuted);
  Say(C, L - 40, T - 2, '+50', 7, CMuted);
  Say(C, L - 40, B - 10, '−50', 7, CMuted);

  ColW := (R - L) div 7;
  for I := 0 to 6 do
    begin
      D := S.Day(I);
      X := L + I * ColW + ColW div 2;
      if FCauses then
        begin
          PosSum := 0; NegSum := 0;
          for J := 0 to 4 do
            begin
              if D.Causes[J] > 0 then
                begin
                  Ht := RndHalfUp(D.Causes[J] * Scale);
                  Y := ZeroY - RndHalfUp(PosSum * Scale);
                  Box(C, X - 16, Y - Ht, X + 16, Y, CauseColor(J));
                  PosSum := PosSum + D.Causes[J];
                end
              else if D.Causes[J] < 0 then
                begin
                  Ht := RndHalfUp(-D.Causes[J] * Scale);
                  Y := ZeroY + RndHalfUp(-NegSum * Scale);
                  Box(C, X - 16, Y, X + 16, Y + Ht, CauseColor(J));
                  NegSum := NegSum + D.Causes[J];
                end;
            end;
          { the net tick, drawn across the stack }
          Y := ZeroY - RndHalfUp(D.DevWan * Scale);
          Seg(C, X - 22, Y, X + 22, Y, CInk, 2);
          SayNum(C, X + 18, Y - 16, FormatFloat('0', D.DevWan), 7, CInk, True);
        end
      else
        begin
          Ht := RndHalfUp(Abs(D.DevWan) * Scale);
          if D.DevWan >= 0 then
            Box(C, X - 22, ZeroY - Ht, X + 22, ZeroY, CBlue)
          else
            Box(C, X - 22, ZeroY, X + 22, ZeroY + Ht, CRed);
          SayNum(C, X + 18, ZeroY - Ht - 14, FormatFloat('0', D.DevWan), 7, CInk, True);
        end;
      Say(C, X - 18, B + 8, D.Name, 8, CInk);
      SayNum(C, X + 18, B + 22, FormatFloat('0.0', D.DevPct) + '%', 7, CMuted);
    end;

  { legend, laid out from the text width so the five chips never collide }
  R := 14;
  for J := 0 to 4 do
    begin
      Box(C, R, H - 26, R + 10, H - 17, CauseColor(J));
      Say(C, R + 14, H - 30, S.CauseName(J), 8, CMuted);
      Inc(R, 14 + C.TextWidth(S.CauseName(J)) + 14);
    end;
  C.Brush.Style := bsClear;

  if not FCauses then
    Say(C, 14, H - 46, '净额一栏的七日结果是 −41 万，可它左边少了 20 万的堆、右边少了 46 万的堆。',
      8, CAmber);
end;

procedure TLoadDevForm.DrawCauses(const C: TCanvas; const W, H: Integer);
var
  S: TLoadDevScene;
  I, J, Order: Integer;
  Y, BarW, Fill, Tmp: Integer;
  MaxAbs: Double;
  Names: array [0 .. 4] of Integer;
  Tn: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '五个原因各动了多少', 9, CInk, True);
  Say(C, 14, 24, '取绝对值排，右边是它占毛额的比例', 8, CMuted);

  for I := 0 to 4 do Names[I] := I;
  for I := 0 to 3 do
    for J := 0 to 3 - I do
      if S.CauseAbs(Names[J]) < S.CauseAbs(Names[J + 1]) then
        begin
          Tn := Names[J]; Names[J] := Names[J + 1]; Names[J + 1] := Tn;
        end;

  MaxAbs := 1;
  for I := 0 to 4 do
    if S.CauseAbs(I) > MaxAbs then MaxAbs := S.CauseAbs(I);

  Y := 48;
  BarW := W - 30;
  for I := 0 to 4 do
    begin
      Order := Names[I];
      Say(C, 14, Y, S.CauseName(Order), 9, CauseColor(Order), True);
      SayNum(C, W - 14, Y, FormatFloat('0', S.CauseAbs(Order)) + ' 万 · '
        + FormatFloat('0.0', S.CauseShare(Order)) + '%', 8, CInk);
      Box(C, 14, Y + 18, 14 + BarW, Y + 28, C_(240, 237, 231));
      Fill := RndHalfUp(BarW * S.CauseAbs(Order) / MaxAbs);
      Box(C, 14, Y + 18, 14 + Math.Max(3, Fill), Y + 28, CauseColor(Order));
      Inc(Y, 42);
    end;

  Seg(C, 14, Y, W - 14, Y, CRule);
  Inc(Y, 10);
  Say(C, 14, Y, '两种备货口径', 9, CInk, True);
  Inc(Y, 24);

  Say(C, 14, Y, '按净额', 8, CMuted);
  SayNum(C, W - 14, Y, FormatFloat('0', S.ReserveNetYuan) + ' 元/周', 9, CRed, True);
  Box(C, 14, Y + 16, 14 + BarW, Y + 26, C_(240, 237, 231));
  Fill := RndHalfUp(BarW * S.ReserveNetYuan / Math.Max(1.0, S.ReserveGrossYuan));
  Box(C, 14, Y + 16, 14 + Math.Max(3, Fill), Y + 26, CRed);

  Inc(Y, 38);
  Say(C, 14, Y, '按毛额', 8, CMuted);
  SayNum(C, W - 14, Y, FormatFloat('0', S.ReserveGrossYuan) + ' 元/周', 9, CGreen, True);
  Box(C, 14, Y + 16, 14 + BarW, Y + 26, C_(240, 237, 231));
  Box(C, 14, Y + 16, 14 + BarW, Y + 26, CGreen);

  Inc(Y, 34);
  if Y + 40 < H then
    begin
      { `Tmp` is kept from the source: a guard that can never fire, left in place
        because removing it would be a silent edit to code that draws nothing }
      Tmp := 0;
      Say(C, 14, Y, Format('差 %.1f 倍；一年就是 %.0f 万元。', [S.UnderFactor,
        S.ReserveYearYuan / 10000]), 8, CInk, True);
      Say(C, 14, Y + 18, Format('只修日历那 84 万：净额从 %.0f 翻到 +%.0f 万，',
        [S.NetWan, S.FixCalendarNetWan]), 8, CAmber);
      Say(C, 14, Y + 34, '从"差一点"变成"多出来"，还是错的。', 8, CAmber);
      Tmp := 1;
      if Tmp = 0 then Exit;
    end;
end;

procedure TLoadDevForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  { a paint handler that raises would leave a blank card and no explanation }
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TLoadDevForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawWeek(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TLoadDevForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawCauses(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TLoadDevForm.ComboPickChange(Sender: TObject);
begin
  { the picker strips the stacks away and keeps only the net - the view that
    makes the week look calm }
  FCauses := ComboPick.ItemIndex = 0;
  PaintPhoto.Invalidate;
  if FCauses then
    UpdateStatus('按原因堆叠：净额短，堆很长')
  else
    UpdateStatus('只画净额：七天都贴着零线，看上去没事');
end;

procedure TLoadDevForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I, J: Integer;
  D: TLoadDay;
  Fn: string;
begin
  { seven days with their five causes, then the net/gross/reserve summary and
    one line per cause }
  Fn := DemoOutFile('load_dev', '.csv');
  L := TStringList.Create;
  try
    L.Add('day,forecast,actual,dev,cause_temp,cause_calendar,cause_biguser,cause_pv,cause_model');
    for I := 0 to 6 do
      begin
        D := FScene.Day(I);
        L.Add(Format('%s,%.0f,%.0f,%.0f,%.0f,%.0f,%.0f,%.0f,%.0f', [D.Name,
          D.ForecastWan, D.ActualWan, D.DevWan, D.Causes[0], D.Causes[1],
          D.Causes[2], D.Causes[3], D.Causes[4]]));
      end;
    L.Add(Format('net,%.0f,gross,%.0f,reserve_net,%.0f,reserve_gross,%.0f,fix_calendar,%.0f',
      [FScene.NetWan, FScene.AbsCauseWan, FScene.ReserveNetYuan,
       FScene.ReserveGrossYuan, FScene.FixCalendarNetWan]));
    for J := 0 to 4 do
      L.Add(Format('cause,%s,%.0f,%.2f%%', [FScene.CauseName(J),
        FScene.CauseAbs(J), FScene.CauseShare(J)]));
    DemoWriteCsv(Fn, L);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TLoadDevForm.BtnAboutClick(Sender: TObject);
var
  S: TLoadDevScene;
begin
  S := FScene;
  ShowMessage('演示 339 ／ 负荷偏差：一周净差 −41 万度，报表写"预测基本准确"。'
    + sLineBreak + sLineBreak
    + Format('把五个原因拆开取绝对值：气温 %.0f 万、日历 %.0f 万、大用户 %.0f 万、'
      + '光伏 %.0f 万、模型 %.0f 万，一共 %.0f 万。净额只有 41 万，'
      + '是因为气温那几天恰好和日历反着走，互相抵掉了。',
      [S.CauseAbs(0), S.CauseAbs(1), S.CauseAbs(2), S.CauseAbs(3), S.CauseAbs(4),
       S.AbsCauseWan])
    + sLineBreak + sLineBreak
    + Format('备货按净额备：41×30 = %.0f 元/周。按毛额备：243×30 = %.0f 元/周。'
      + '差 %.1f 倍，一年 %.0f 万。'
      + '净额是抵消后的余数，不是风险的大小。',
      [S.ReserveNetYuan, S.ReserveGrossYuan, S.UnderFactor, S.ReserveYearYuan / 10000])
    + sLineBreak + sLineBreak
    + Format('只修日历也不行：日历那 84 万是负向的，修完净额从 %.0f 变成 +%.0f 万，'
      + '从一个方向歪到另一个方向。要先看毛额，再决定修哪一项。',
      [S.NetWan, S.FixCalendarNetWan]));
end;

procedure TLoadDevForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TLoadDevForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the seven diverging columns on the left, which is what the
    Delphi source captures }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(560, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(430, PaintPhoto.ClientHeight);
    DrawWeek(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TLoadDevForm.SaveWindow(const AFileName: string): Boolean;
begin
  { a GDI BitBlt of an LCL window comes back black on this machine; the host
    helper draws the form into a bitmap through the widgetset instead }
  Result := CaptureForm(Self, AFileName);
end;

function TLoadDevForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TLoadDevForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TLoadDevForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
