unit _336_MenuForm;

{

  Window for demo 336 - menu engineering (LCL).

  Ported from S:\Industry_Demo\_336_MenuEng\_336_MenuForm.pas.

  Left card is the classic quadrant scatter and nothing else: twelve dishes,
  units across, margin percent up, the two medians cutting the plane into four.
  The quadrant captions carry the money, because that is the part the textbook
  leaves out.  Right card is the money-by-quadrant bars in descending order,
  then the two yuan test as two facing bars.

      header
      KPI (units / revenue / margin / the wrong champion)
      +------------------------------+-------------------+
      | scatter + medians + labels   | quadrant bars     |
      |                              | two-yuan test     |
      +------------------------------+-------------------+
      bottom: ranking emphasis, export, about

  Port notes:
    * the drawing code is the source's, coordinate for coordinate, so the
      preview can be compared pixel for pixel;
    * `Min`/`Max` are spelled `Math.Min`/`Math.Max` and mixed literals are
      written with a decimal point, otherwise FPC cannot choose an overload;
    * `Lines.SaveToFile(name, TEncoding.UTF8)` has no FPC counterpart, so the
      csv goes through `DemoWriteCsv`;
    * the preview is a `TBitmap` saved with a `.png` extension - LCL picks the
      writer from the extension, so `TPngImage` stays out of the unit;
    * the combo index is set in FormShow behind FSilent (defect #19);
    * `FormClose` writes `<exe>_screen.png`, the same evidence a `--shot` run
      leaves, so the click sweep has a picture of its last state.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _336_MenuScene;

type
  TMenuForm = class(TForm)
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
    FScene: TMenuScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FByMoney: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawGrid(const C: TCanvas; const W, H: Integer);
    procedure DrawMoney(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
    function QuadColor(const AQuad: TQuad): TColor;
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  MenuForm336: TMenuForm;

implementation

{$R *.lfm}

const
  UnitsMax = 9000.0;
  PctMin = 50.0;
  PctMax = 85.0;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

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
  const AColor: TColor);
var
  T, Len, Dx, Dy: Integer;
begin
  { drawn by hand in 4 pixel dashes with an 8 pixel period: a dashed pen style
    is widgetset dependent and would not match the VCL baseline }
  Len := Round(Sqrt(Sqr(X2 - X1) + Sqr(Y2 - Y1)));
  if Len <= 0 then Exit;
  Dx := X2 - X1; Dy := Y2 - Y1;
  T := 0;
  while T < Len do
    begin
      C.Pen.Color := AColor;
      C.MoveTo(X1 + Dx * T div Len, Y1 + Dy * T div Len);
      C.LineTo(X1 + Dx * Math.Min(T + 4, Len) div Len,
        Y1 + Dy * Math.Min(T + 4, Len) div Len);
      Inc(T, 8);
    end;
end;

function Pick(const ATest: Boolean; const AYes, ANo: TColor): TColor;
begin
  if ATest then Result := AYes else Result := ANo;
end;

procedure TMenuForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('336 menu engineering');

  CDesk := C_(234, 232, 228);
  CCard := C_(255, 255, 255);
  CRule := C_(214, 212, 206);
  CInk := C_(34, 32, 30);
  CMuted := C_(120, 116, 110);
  CRed := C_(172, 52, 44);
  CGreen := C_(36, 106, 70);
  CBlue := C_(42, 76, 128);
  CAmber := C_(188, 132, 30);

  FScene := TMenuScene.Create;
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

  Caption := '336 菜品分析 — 毛利率第一那道菜，一个月只赚两万一';
  LblTitle.Caption := '菜 单 工 程';
  LblSub.Caption := '336 · 12 道菜 · 39,900 份 · 毛利 54.70 万 · 四象限与两条排名';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '四 象 限';
  LblPhotoTag.Caption := '横轴月销、纵轴毛利率，中位数切四块；四个角写着各自扛的钱';
  LblCheckTitle.Caption := '钱 在 哪 个 角';
  LblCheckTag.Caption := '四象限毛利额降序，下面同样的 2 元两笔账';

  LblPickCap.Caption := '点亮哪条排名';
  BtnExport.Caption := '导出菜单表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('按毛利额（钱）');
  ComboPick.Items.Add('按毛利率（百分比）');
end;

procedure TMenuForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TMenuForm.FormShow(Sender: TObject);
begin
  { A combo box cannot take its index in FormCreate: in an LCL process that
    reaches the widget and dies with EOSError 6 (defect #19).

    `FByMoney` is deliberately left at False.  In the VCL source the combo index
    is set in FormCreate and `CB_SETCURSEL` does not raise `CBN_SELCHANGE`, so
    `ComboPickChange` never runs and the flag stays False: the window opens
    saying 按毛利额 while the scatter rings the percentage champion (米饭).
    That contradiction is the source's, and the preview only matches if the port
    reproduces it - a user who actually clicks the picker gets the right state. }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先看四个角的钱，再看两条排名怎么打架');
end;

procedure TMenuForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves; the click sweep can
    only be stopped by closing the window, so this is its last picture. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TMenuForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TMenuForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，grid 按新宽高重算比例');
  FReady := True;
end;

procedure TMenuForm.Layout;
var
  W: Integer;
begin
  { four KPI cells share one row; the scatter card keeps 62 % of the body - the
    clamps are the source's, so neither card can be squeezed unreadable }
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
  CardPhoto.Width := W * 62 div 100;
  if CardPhoto.Width < 520 then CardPhoto.Width := 520;
  if CardPhoto.Width > W - 340 then CardPhoto.Width := W - 340;
  if CardPhoto.Width < 320 then CardPhoto.Width := 320;
end;

procedure TMenuForm.UpdateKpi;
var
  S: TMenuScene;
begin
  S := FScene;
  Cap1.Caption := '月 销';
  Val1.Caption := FormatFloat('#,##0', S.UnitsAll) + ' 份';
  Det1.Caption := '营收 ' + FormatFloat('0.00', S.RevenueAll / 10000) + ' 万';

  Cap2.Caption := '毛 利 额';
  Val2.Caption := FormatFloat('0.00', S.MarginAll / 10000) + ' 万';
  Det2.Caption := '综合毛利率 ' + FormatFloat('0.00', S.PctAll) + '%';

  Cap3.Caption := '毛 利 率 第 一';
  Val3.Caption := S.Dish(S.RiceIdx).Name;
  Det3.Caption := FormatFloat('0.0', S.Dish(S.RiceIdx).Pct) + '%，月毛利 '
    + FormatFloat('0.00', S.Dish(S.RiceIdx).Yuan / 10000) + ' 万';

  Cap4.Caption := '毛 利 额 第 一';
  Val4.Caption := S.Dish(S.FishIdx).Name;
  Det4.Caption := '却是"瘦狗"，' + FormatFloat('0.00', S.Dish(S.FishIdx).Yuan / 10000) + ' 万';
end;

procedure TMenuForm.UpdateStatus(const ANote: string);
var
  S: TMenuScene;
begin
  S := FScene;
  LblStatus.Caption := Format('毛利 %.2f 万 ／ 钱最多的角 %s %.2f 万 ／ %s',
    [S.MarginAll / 10000, S.QuadName(S.BiggestQuad),
     S.QuadYuan(S.BiggestQuad) / 10000, ANote]);
end;

function TMenuForm.QuadColor(const AQuad: TQuad): TColor;
begin
  case AQuad of
    qStar: Result := CBlue;
    qPlow: Result := CGreen;
    qPuzzle: Result := CAmber;
  else
    Result := CRed;
  end;
end;

{ Delphi 32-bit keeps Double intermediates in 80-bit x87 registers
  ({$EXCESSPRECISION ON}), so a product that is an exact .5 in Double arithmetic
  lands a hair above the tie and Delphi's Round steps up; FPC on x86_64 runs on
  SSE, stops dead on the tie and takes the half-to-even branch. Every coordinate
  in this grid is positive, so rounding .5 upwards reproduces the VCL pixels
  (measured on the baseline: Delphi Round(900 * Ux) = 69, FPC = 68). }
function RndHalfUp(const V: Double): Integer;
begin
  { same rule as 337: round .5 away from zero, and keep the sign right - a bare
    `Trunc(V + 0.5)` would turn -0.5 into 0 instead of -1 }
  if V >= 0 then
    Result := Trunc(V + 0.5)
  else
    Result := Trunc(V - 0.5);
end;

procedure TMenuForm.DrawGrid(const C: TCanvas; const W, H: Integer);
var
  S: TMenuScene;
  L, T, R, B, I, X, Y, R2, Idx, MX, MY: Integer;
  D: TDish;
  Ux, Py: Double;
  Dg: TColor;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '销量 × 毛利率，中位数切四块', 9, CInk, True);
  Say(C, 14, 24, Format('竖线 月销 %.0f 份　横线 毛利率 %.1f%%　点的颜色＝所在象限',
    [S.UnitsMedian, S.PctMedian]), 8, CMuted);

  { the plotting area: leave room for the axis labels on the left and the point
    names on the right, and never let it collapse below 200 x 160 }
  L := 58; T := 62; R := W - 96; B := H - 54;
  if R - L < 200 then R := L + 200;
  if B - T < 160 then B := T + 160;

  Box(C, L, T, R, B, C_(250, 250, 248));

  { the axis scales must be Double: FPC types an untyped real constant as the
    smallest real that holds it, so `(R - L) / UnitsMax` would be computed in
    Single and the dots would land a pixel off the VCL baseline (see the port
    note on real literals) }
  Ux := Double(R - L) / Double(UnitsMax);
  Py := Double(B - T) / Double(PctMax - PctMin);
  MX := L + RndHalfUp(S.UnitsMedian * Ux);
  MY := B - RndHalfUp((S.PctMedian - PctMin) * Py);

  Dashed(C, MX, T, MX, B, C_(176, 176, 168));
  Dashed(C, L, MY, R, MY, C_(176, 176, 168));

  { quadrant captions with the money they carry }
  Say(C, L + 8, T + 6, '谜题 ' + FormatFloat('0.00', S.QuadYuan(qPuzzle) / 10000) + ' 万',
    7, CAmber, True);
  Say(C, MX + 8, T + 6, '明星 ' + FormatFloat('0.00', S.QuadYuan(qStar) / 10000) + ' 万',
    7, CBlue, True);
  Say(C, L + 8, B - 18, '瘦狗 ' + FormatFloat('0.00', S.QuadYuan(qDog) / 10000) + ' 万',
    7, CRed, True);
  Say(C, MX + 8, B - 18, '耕马 ' + FormatFloat('0.00', S.QuadYuan(qPlow) / 10000) + ' 万',
    7, CGreen, True);

  Seg(C, L, B, R, B, CInk);
  Seg(C, L, T, L, B, CInk);
  Say(C, L - 34, B - 6, '0', 7, CMuted);
  Say(C, R - 30, B + 4, '9000 份', 7, CMuted);
  Say(C, L - 44, T - 2, '85%', 7, CMuted);
  Say(C, L - 44, B - 12, '50%', 7, CMuted);

  { the dot radius follows the picker: rank 1 is 12 px, rank 2 is 10 px, the
    rest are 6 - so the rank change is visible without reading a label }
  Dg := C_(210, 206, 198);
  for I := 0 to 11 do
    begin
      D := S.Dish(I);
      X := L + RndHalfUp(D.Units * Ux);
      Y := B - RndHalfUp((D.Pct - PctMin) * Py);
      if FByMoney then
        begin
          if I = S.ByYuan(0) then R2 := 12
          else if I = S.ByYuan(1) then R2 := 10
          else R2 := 6;
        end
      else
        begin
          if I = S.ByPct(0) then R2 := 12
          else if I = S.ByPct(1) then R2 := 10
          else R2 := 6;
        end;
      C.Brush.Color := QuadColor(D.Quad);
      C.Brush.Style := bsSolid;
      C.Pen.Color := CCard;
      C.Pen.Width := 2;
      C.Ellipse(X - R2, Y - R2, X + R2, Y + R2);
      C.Pen.Width := 1;
      Dg := QuadColor(D.Quad);
      { the champion of the active ranking gets a ring, so the two rankings can
        be compared without moving the mouse }
      if (FByMoney and (I = S.ByYuan(0))) or ((not FByMoney) and (I = S.ByPct(0))) then
        begin
          C.Pen.Color := CInk;
          C.Pen.Width := 1;
          C.Brush.Style := bsClear;
          C.Ellipse(X - R2 - 3, Y - R2 - 3, X + R2 + 3, Y + R2 + 3);
        end;
      Say(C, X + R2 + 2, Y - 7, D.Name, 7, Dg);
    end;

  C.Brush.Style := bsClear;
  Say(C, 14, H - 22, '钱最多的角是「瘦狗」：' + S.Dish(S.FishIdx).Name + ' '
    + FormatFloat('0.00', S.Dish(S.FishIdx).Yuan / 10000) + ' 万，课表上却说该砍它。', 8, CRed);
end;

procedure TMenuForm.DrawMoney(const C: TCanvas; const W, H: Integer);
var
  S: TMenuScene;
  Q: TQuad;
  Order: array [0 .. 3] of TQuad;
  I, J, Y, BarW, Fill, Best: Integer;
  MaxY, Tmp: Double;
  Tq: TQuad;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '四象限各扛多少钱', 9, CInk, True);
  Say(C, 14, 24, '按毛利额降序，括号里是道数与占比', 8, CMuted);

  { a selection sort over four quadrants: small enough to spell out, and no
    library sort is allowed here anyway }
  for I := 0 to 3 do Order[I] := TQuad(I);
  for I := 0 to 2 do
    begin
      Best := I;
      for J := I + 1 to 3 do
        if S.QuadYuan(Order[J]) > S.QuadYuan(Order[Best]) then Best := J;
      Tq := Order[I]; Order[I] := Order[Best]; Order[Best] := Tq;
    end;

  MaxY := 1;
  for I := 0 to 3 do
    if S.QuadYuan(Order[I]) > MaxY then MaxY := S.QuadYuan(Order[I]);

  Y := 52;
  BarW := W - 32;
  for I := 0 to 3 do
    begin
      Q := Order[I];
      Say(C, 14, Y, S.QuadName(Q), 9, QuadColor(Q), True);
      Say(C, 14 + C.TextWidth(S.QuadName(Q)) + 8, Y + 2,
        Format('%d 道 · %.1f%%', [S.CountOf(Q), S.QuadShare(Q)]), 7, CMuted);
      SayNum(C, W - 14, Y, FormatFloat('0.00', S.QuadYuan(Q) / 10000) + ' 万', 8, CInk);
      Box(C, 14, Y + 20, 14 + BarW, Y + 32, C_(240, 238, 232));
      Fill := Round(BarW * S.QuadYuan(Q) / MaxY);
      Box(C, 14, Y + 20, 14 + Fill, Y + 32, QuadColor(Q));
      Inc(Y, 48);
    end;

  Seg(C, 14, Y - 2, W - 14, Y - 2, CRule);
  Say(C, 14, Y + 6, '同样的 2 元，两个方向（骑在耕马' + S.Dish(S.PlowIdx).Name + '上）',
    9, CInk, True);

  { two facing bars on one scale, so 4.3 times is a length, not a percentage }
  Tmp := Math.Max(S.GainCost, Math.Max(S.GainPrice, 1.0));
  Inc(Y, 30);
  Say(C, 14, Y, '涨价 2 元', 8, CMuted);
  Say(C, 76, Y, '−6% 销量', 7, CAmber);
  SayNum(C, W - 14, Y, FormatFloat('0', S.GainPrice) + ' 元', 8, CRed, True);
  Box(C, 14, Y + 18, 14 + BarW, Y + 27, C_(240, 238, 232));
  Fill := Round(BarW * S.GainPrice / Tmp);
  Box(C, 14, Y + 18, 14 + Math.Max(2, Fill), Y + 27, CRed);

  Inc(Y, 40);
  Say(C, 14, Y, '降本 2 元', 8, CMuted);
  Say(C, 76, Y, '份数不变', 7, CGreen);
  SayNum(C, W - 14, Y, FormatFloat('0', S.GainCost) + ' 元', 8, CGreen, True);
  Box(C, 14, Y + 18, 14 + BarW, Y + 27, C_(240, 238, 232));
  Fill := Round(BarW * S.GainCost / Tmp);
  Box(C, 14, Y + 18, 14 + Math.Max(2, Fill), Y + 27, CGreen);

  C.Brush.Style := bsClear;
  Say(C, 14, H - 22, Format('同一笔 2 元，降本是涨价的 %.1f 倍。', [S.GainRatio]), 8, CInk, True);
end;

procedure TMenuForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  { A paint handler that raises would leave a blank card and no explanation;
    this is the explanation. }
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TMenuForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawGrid(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TMenuForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawMoney(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TMenuForm.ComboPickChange(Sender: TObject);
begin
  { the picker changes which ranking the scatter highlights and what the status
    line argues - it never changes the data }
  FByMoney := ComboPick.ItemIndex = 0;
  PaintPhoto.Invalidate;
  if FByMoney then
    UpdateStatus('按钱的排名：' + FScene.Dish(FScene.ByYuan(0)).Name + ' 第一，在瘦狗角')
  else
    UpdateStatus('按百分比的排名：' + FScene.Dish(FScene.ByPct(0)).Name
      + ' 第一，可它只赚两万一');
end;

procedure TMenuForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  D: TDish;
  Fn: string;
begin
  { all twelve dishes with both ranks, so the csv shows the disagreement itself }
  Fn := DemoOutFile('menu', '.csv');
  L := TStringList.Create;
  try
    L.Add('no,name,cost,price,units,pct,yuan,quad,rank_pct,rank_yuan');
    for I := 0 to 11 do
      begin
        D := FScene.Dish(I);
        L.Add(Format('%d,%s,%.1f,%.0f,%.0f,%.2f,%.0f,%s,%d,%d', [D.No, D.Name,
          D.Cost, D.Price, D.Units, D.Pct, D.Yuan, FScene.QuadName(D.Quad),
          D.RankPct, D.RankYuan]));
      end;
    DemoWriteCsv(Fn, L);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TMenuForm.BtnAboutClick(Sender: TObject);
var
  S: TMenuScene;
begin
  S := FScene;
  ShowMessage('演示 336 ／ 菜单工程：一个古老的 2×2 网格，被读错了很多年。'
    + sLineBreak + sLineBreak
    + '网格横轴月销、纵轴毛利率，中位数切出明星/耕马/谜题/瘦狗。'
    + '问题是：百分比不是钱。米饭 80% 毛利率，一个月 9000 碗，赚 2.16 万；'
    + '水煮鱼 58.6%，被归进"瘦狗"，一个月赚 8.84 万，是全店第一。'
    + sLineBreak + sLineBreak
    + Format('四象限的钱：明星 %.2f 万、耕马 %.2f 万、谜题 %.2f 万、瘦狗 %.2f 万。'
      + '钱最多的那个角，正是课表说该砍的那个。',
      [S.QuadYuan(qStar) / 10000, S.QuadYuan(qPlow) / 10000,
       S.QuadYuan(qPuzzle) / 10000, S.QuadYuan(qDog) / 10000])
    + sLineBreak + sLineBreak
    + Format('最后那 2 元：涨 2 元，掉 6%% 的量，多赚 %.0f；'
      + '成本降 2 元，量不动，多赚 %.0f。同样 2 元，差 %.1f 倍。',
      [S.GainPrice, S.GainCost, S.GainRatio]));
end;

procedure TMenuForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TMenuForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the quadrant scatter on the left - twelve dots, two dashed
    medians, four captions - and that is what the Delphi source captures. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(620, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(440, PaintPhoto.ClientHeight);
    DrawGrid(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TMenuForm.SaveWindow(const AFileName: string): Boolean;
begin
  { A GDI BitBlt of an LCL window comes back black on this machine; the host
    helper draws the form into a bitmap through the widgetset instead. }
  Result := CaptureForm(Self, AFileName);
end;

function TMenuForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TMenuForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TMenuForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
