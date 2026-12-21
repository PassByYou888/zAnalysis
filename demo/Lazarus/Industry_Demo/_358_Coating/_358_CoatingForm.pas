unit _358_CoatingForm;

{

  Window for demo 358 - coating weight across the web.

  The left card is three bands stacked on one x axis: the strip itself, the
  lamp that lights it, and the dry thickness the strip really carries.  They
  share the axis on purpose.  The middle band is the culprit: it is two and a
  half percent brighter in the middle, and at this opacity that is worth two
  and a half micrometres - three times the spec - so a reader that ignores it
  will be right in the middle and wrong at both edges of every roll.

  The right card is the same six windows seen through five different rulers:
  truth as a stair, the spec as a band, the five routes as polylines, and the
  bill of each under them.  The question is never "which line is closest"; it
  is "which line sends the operator to the die lip for nothing".

      header
      KPI (best route / its error / false stops / money)
      +---------------------------+-------------------------+
      | strip                     | six windows, five rulers|
      | lamp                      | bill rows               |
      | truth + best route        |                         |
      +---------------------------+-------------------------+
      bottom: window picker, export, about

  Ported from S:\Industry_Demo\_358_Coating\_358_CoatingForm.pas (VCL).  The
  widget set is LCL now, so:

  * `TEncoding.UTF8` does not exist in FPC; the csv goes through DemoWriteCsv,
    which is the shared helper every demo in this port uses.
  * the preview and the window image go through the shared SaveBitmapAs /
    CaptureForm helpers, so a .png is a real png here.
  * the strip is built through ScanLine as in the source, with PByteArray
    dereferenced as Row^[...] - FPC does not auto-dereference a pointer to an
    array the way dcc32 does.
  * `%0.f` in the source's bill row is written `%.0f`: same output, and FPC
    rejects the dangling zero.

}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _358_CoatingScene;

type
  TCoatingForm = class(TForm)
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
    FScene: TCoatingScene;
    FStrip: Graphics.TBitmap;
    FFatal: string;
    FReady: Boolean;
    FSel: Integer;
    procedure Layout;
    procedure BuildStrip;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPart(const C: TCanvas; const W, H: Integer);
    procedure DrawRulers(const C: TCanvas; const W, H: Integer);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  CoatingForm358: TCoatingForm;

implementation

{$R *.lfm}

const
  { the share of the body the strip card takes; the source writes 0.54 inline }
  PartShare: Double = 0.54;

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
    3: Result := CGreen;
    4: Result := CBlue;
  else
    Result := CViolet;
  end;
end;

procedure TCoatingForm.FormCreate(Sender: TObject);
begin
  { every run leaves <exe>_run.log behind, so a sweep can be read back later }
  EvidenceBegin('358 coating weight, five rulers over six windows');

  CDesk := C_(233, 231, 224);
  CCard := C_(252, 251, 248);
  CRule := C_(210, 208, 200);
  CInk := C_(32, 31, 28);
  CMuted := C_(122, 119, 112);
  CRed := C_(174, 46, 38);
  CGreen := C_(24, 104, 66);
  CBlue := C_(34, 74, 130);
  CAmber := C_(184, 122, 20);
  CViolet := C_(124, 60, 126);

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

  Caption := '358 极片涂布 — 灯亮一点，尺子就偏两微米';
  LblTitle.Caption := '灯 亮 一 点，尺 子 偏 两 微 米';
  LblSub.Caption := '358 · 自建涂布带（1200x320，六窗 52.3–53.05 um，标称 52±0.8）· 一个百分点＝一微米';
  BtnClose.Caption := '关闭';

  LblPartTitle.Caption := '带 子、灯、厚 度';
  LblPartTag.Caption := '三条带共用一根横轴；中间那条就是所有麻烦的来源';
  LblHeatTitle.Caption := '六 个 窗，五 把 尺';
  LblHeatTag.Caption := '灰带＝公差 ±0.8 um；折线＝五条路线读到的厚度';

  LblPickCap.Caption := '看哪个窗';
  BtnExport.Caption := '导出六窗';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('W1 52.90 um 越限');
  ComboPick.Items.Add('W2 52.60 um');
  ComboPick.Items.Add('W3 52.30 um');
  ComboPick.Items.Add('W4 53.05 um 越限');
  ComboPick.Items.Add('W5 52.60 um');
  ComboPick.Items.Add('W6 52.90 um 越限');
  { deliberately set before the scene exists: the guard in ComboPickChange and
    the nil check in UpdateStatus are what keep this honest }
  ComboPick.ItemIndex := 0;
  FSel := 0;

  FStrip := Graphics.TBitmap.Create;
  FScene := TCoatingScene.Create;
  try
    FScene.Prepare;
    BuildStrip;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TCoatingForm.BuildStrip;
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
          G := FScene.GreyAt(X, Y);
          P^[X * 3] := G;
          P^[X * 3 + 1] := G;
          P^[X * 3 + 2] := G;
        end;
    end;
end;

procedure TCoatingForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FStrip.Free;
end;

procedure TCoatingForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('先看中间那条灯线：两端比中间暗 2.5%，那就是 2.5 微米的厚度');
end;

procedure TCoatingForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TCoatingForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPart.Invalidate;
  PaintHeat.Invalidate;
  if FReady then UpdateStatus('窗口变了，三条带和五条折线按新比例重画');
  FReady := True;
end;

procedure TCoatingForm.Layout;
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

procedure TCoatingForm.UpdateKpi;
var
  S: TCoatingScene;
  B: Integer;
begin
  S := FScene;
  if S = nil then Exit;
  B := S.BestRoute;

  Cap1.Caption := '最 省 的 一 条';
  Val1.Caption := S.RouteOf(B).Key;
  Det1.Caption := S.RouteOf(B).Name;

  Cap2.Caption := '它 的 平 均 误 差';
  Val2.Caption := FormatFloat('0.00', S.RouteOf(B).Mae) + ' um';
  Det2.Caption := Format('偏差 %s um，最差 %.2f um', [SignedF(S.RouteOf(B).Bias),
    S.RouteOf(S.WorstRoute).Mae]);

  Cap3.Caption := '白 停 线 的 窗 口';
  Val3.Caption := FormatFloat('0.0', S.RouteOf(B).False_ * 6) + ' / 6';
  Det3.Caption := '每卷；公差 ±0.8 um，误报就停线调模';

  Cap4.Caption := '换 把 尺 一 年 省';
  Val4.Caption := FormatFloat('0', S.GainPerYear / 10000) + ' 万';
  Det4.Caption := Format('每卷 %.0f 元', [S.GainPerPart]);
end;

procedure TCoatingForm.UpdateStatus(const ANote: string);
var
  S: TCoatingScene;
  I: Integer;
  T: string;
begin
  S := FScene;
  if S = nil then Exit;
  T := '';
  for I := 1 to 5 do
    T := T + Format('%s %.2f  ', [S.RouteOf(I).Key, S.RouteOf(I).Mae]);
  LblStatus.Caption := Format('误差（um）：%s／%s', [T, ANote]);
end;

{ ------------------------------------------------------------- left card }

procedure TCoatingForm.DrawPart(const C: TCanvas; const W, H: Integer);
var
  S: TCoatingScene;
  I, L, T, AW, AH, Y, X, BY, BH, TH, PH, PY: Integer;
  V, MinT, MaxT: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 18;
  T := 40;
  AW := W - 36;
  AH := Round((H - 120) * 0.34);
  if AH < 90 then AH := 90;

  { band 1: the strip }
  Box(C, L, T, L + AW, T + AH, C_(244, 243, 239));
  C.StretchDraw(Rect(L, T, L + AW, T + AH), FStrip);
  C.Brush.Style := bsClear;
  C.Pen.Color := CRule;
  C.Rectangle(L - 1, T - 1, L + AW + 1, T + AH + 1);
  for I := 0 to 5 do
    begin
      X := L + Round(I * AW / 6);
      Seg(C, X, T, X, T + AH, C_(255, 255, 255), 1);
      if I = FSel then
        begin
          C.Pen.Color := CAmber;
          C.Pen.Width := 2;
          C.Rectangle(X + 1, T + 1, L + Round((I + 1) * AW / 6) - 1, T + AH - 1);
          C.Pen.Width := 1;
        end;
      Say(C, X + 6, T + AH - 22, Format('W%d', [I + 1]), 10, C_(255, 255, 255), True);
    end;
  Say(C, L, T - 16, '带 子：六 个 窗 口（每窗 200 px ＝ 200 mm）', 9, CInk, True);

  { band 2: the lamp }
  BY := T + AH + 34;
  BH := Round((H - 120) * 0.22);
  if BH < 54 then BH := 54;
  Box(C, L, BY, L + AW, BY + BH, C_(250, 249, 246));
  Seg(C, L, BY + BH, L + AW, BY + BH, CRule);
  for X := 0 to AW - 1 do
    begin
      V := S.IllumAt(Round(X / Max(1, AW - 1) * (S.W - 1)));
      PY := BY + BH - Round((V - 0.970) / 0.034 * BH);
      if X = 0 then C.MoveTo(L + X, PY) else C.LineTo(L + X, PY);
    end;
  Seg(C, L, BY + BH - Round((1.0 - 0.970) / 0.034 * BH), L + AW,
    BY + BH - Round((1.0 - 0.970) / 0.034 * BH), CRule, 1, True);
  Say(C, L, BY - 15, '灯：中间 1.000，两端 0.975（虚线＝中间）', 9, CInk, True);
  Say(C, L + AW - 150, BY + 4, '2.5% 光 ＝ 2.5 um 厚度', 9, CRed);

  { band 3: truth and the best route's reading }
  TH := T + AH + 34 + BH + 40;
  PH := H - TH - 32;
  if PH < 70 then PH := 70;
  MinT := 50.2;
  MaxT := 53.6;
  Box(C, L, TH, L + AW, TH + PH, C_(250, 249, 246));
  { the spec band }
  Box(C, L, TH + PH - Round((_358_CoatingScene.CoNominal + _358_CoatingScene.CoTol - MinT) /
    (MaxT - MinT) * PH), L + AW,
    TH + PH - Round((_358_CoatingScene.CoNominal - _358_CoatingScene.CoTol - MinT) /
    (MaxT - MinT) * PH), C_(236, 243, 236));
  Seg(C, L, TH + PH - Round((_358_CoatingScene.CoNominal - MinT) / (MaxT - MinT) * PH),
    L + AW, TH + PH - Round((_358_CoatingScene.CoNominal - MinT) / (MaxT - MinT) * PH),
    CGreen, 1, True);

  for I := 0 to 5 do
    begin
      X := L + Round(I * AW / 6);
      Y := TH + PH - Round((S.TrueOf(I) - MinT) / (MaxT - MinT) * PH);
      Box(C, X + 4, Y, X + Round(AW / 6) - 4, TH + PH, C_(214, 210, 200));
      Say(C, X + 8, Y - 15, Format('%.1f', [S.TrueOf(I)]), 9, CInk);
      PY := TH + PH - Round((S.MeasOf(S.BestRoute, I) - MinT) / (MaxT - MinT) * PH);
      C.Brush.Color := CGreen;
      C.Pen.Color := CGreen;
      C.Ellipse(X + Round(AW / 12) - 4, PY - 4, X + Round(AW / 12) + 4, PY + 4);
      C.Brush.Style := bsClear;
    end;
  Say(C, L, TH - 15, Format('厚度：灰块＝真值，绿点＝%s 读到的', [S.RouteOf(S.BestRoute).Key]),
    9, CInk, True);
  Say(C, L, TH + PH + 4, Format('绿带＝52±0.8 um；W1 %.2f、W4 %.2f、W6 %.2f 三个窗真的越线，W4 只超了 %.2f',
    [S.TrueOf(0), S.TrueOf(3), S.TrueOf(5), S.TrueOf(3) - 52.8]), 9, CMuted);
end;

{ ------------------------------------------------------------ right card }

procedure TCoatingForm.DrawRulers(const C: TCanvas; const W, H: Integer);
var
  S: TCoatingScene;
  I, K, L, T, CW, CH, PX, PY, CellW, RowH, MaxBill, Best: Integer;
  MinT, MaxT, D: Double;
  Col: TColor;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  if S = nil then Exit;

  L := 52;
  T := 46;
  CW := W - 72;
  CH := Round(H * 0.46);
  MinT := 50.2;
  MaxT := 53.6;
  Best := S.BestRoute;
  CellW := CW div 6;

  { the spec band and the truth stair }
  Box(C, L, T + CH - Round((52 + 0.8 - MinT) / (MaxT - MinT) * CH), L + CW,
    T + CH - Round((52 - 0.8 - MinT) / (MaxT - MinT) * CH), C_(234, 242, 234));
  Seg(C, L, T + CH - Round((52 - MinT) / (MaxT - MinT) * CH), L + CW,
    T + CH - Round((52 - MinT) / (MaxT - MinT) * CH), CGreen, 1, True);
  for I := 0 to 5 do
    begin
      PX := L + I * CellW;
      PY := T + CH - Round((S.TrueOf(I) - MinT) / (MaxT - MinT) * CH);
      Seg(C, PX, PY, PX + CellW, PY, C_(120, 118, 112), 3);
      Say(C, PX + CellW div 2 - 10, T + CH + 6, Format('W%d', [I + 1]), 9, CMuted);
    end;
  Say(C, L, T - 16, '灰阶梯＝真值；绿带＝公差；虚线＝标称 52', 9, CInk, True);

  { five rulers }
  for K := 1 to 5 do
    begin
      Col := RouteColor(K);
      for I := 0 to 5 do
        begin
          PX := L + I * CellW + CellW div 2;
          PY := T + CH - Round((S.MeasOf(K, I) - MinT) / (MaxT - MinT) * CH);
          if I = 0 then C.MoveTo(PX, PY) else C.LineTo(PX, PY);
        end;
      C.Pen.Color := Col;
      C.Pen.Width := 2;
      for I := 0 to 5 do
        begin
          PX := L + I * CellW + CellW div 2;
          PY := T + CH - Round((S.MeasOf(K, I) - MinT) / (MaxT - MinT) * CH);
          if I > 0 then
            begin
              C.MoveTo(L + (I - 1) * CellW + CellW div 2,
                T + CH - Round((S.MeasOf(K, I - 1) - MinT) / (MaxT - MinT) * CH));
              C.LineTo(PX, PY);
            end;
          C.Brush.Color := Col;
          C.Ellipse(PX - 3, PY - 3, PX + 3, PY + 3);
          C.Brush.Style := bsClear;
        end;
      C.Pen.Width := 1;
      Say(C, L + CW + 2, T + 10 + (K - 1) * 16, S.RouteOf(K).Key, 9, Col, K = Best);
    end;
  Say(C, L, T + CH + 24, '纵轴 50.2–53.6 um：整张图只有三微米高，所以两条线差半微米也看得见',
    9, CMuted);

  { bills, one row each }
  RowH := (H - (T + CH + 46) - 18) div 5;
  if RowH < 26 then RowH := 26;
  MaxBill := 1;
  for I := 1 to 5 do
    if Round(S.RouteOf(I).Bill) > MaxBill then MaxBill := Round(S.RouteOf(I).Bill);
  for I := 1 to 5 do
    begin
      Col := RouteColor(I);
      PY := T + CH + 46 + (I - 1) * RowH;
      Say(C, 8, PY + 2, S.RouteOf(I).Key, 9, Col, True);
      Box(C, 34, PY + 2, 34 + Round((W - 210) * S.RouteOf(I).Bill / MaxBill), PY + RowH - 8, Col);
      { the source writes the money item as %0.f; dcc32 reads that as "no width,
        default precision", i.e. two decimals, while FPC raises EConvertError on
        it, so the port spells out %.2f and lands on the same text }
      Say(C, W - 168, PY + 1, Format('%.2f um 误报 %.0f  %.2f 万', [S.RouteOf(I).Mae,
        S.RouteOf(I).Out * 6, S.RouteOf(I).Bill / 10000]), 9, CInk);
      if I = Best then
        begin
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.Brush.Style := bsClear;
          C.Rectangle(32, PY, W - 176, PY + RowH - 6);
          C.Pen.Width := 1;
        end;
    end;
  Say(C, 8, H - 16, '误报窗口数 / 卷（6 个窗）；一次停线 1400 元，一卷漏判 6000 元', 9, CMuted);
  D := S.GainPerYear;
  Say(C, W - 168, H - 16, Format('年差 %.0f 万', [D / 10000]), 9, CGreen, True);
end;

{ ---------------------------------------------------------------- events }

procedure TCoatingForm.PaintPartPaint(Sender: TObject);
begin
  DrawPart(PaintPart.Canvas, PaintPart.ClientWidth, PaintPart.ClientHeight);
end;

procedure TCoatingForm.PaintHeatPaint(Sender: TObject);
begin
  DrawRulers(PaintHeat.Canvas, PaintHeat.ClientWidth, PaintHeat.ClientHeight);
end;

procedure TCoatingForm.ComboPickChange(Sender: TObject);
begin
  if (ComboPick.ItemIndex >= 0) and (ComboPick.ItemIndex <= 5) and (FScene <> nil) then
    begin
      FSel := ComboPick.ItemIndex;
      PaintPart.Invalidate;
      UpdateStatus(Format('W%d 真值 %.2f um，五条路线 %.2f / %.2f / %.2f / %.2f / %.2f',
        [FSel + 1, FScene.TrueOf(FSel), FScene.MeasOf(1, FSel), FScene.MeasOf(2, FSel),
        FScene.MeasOf(3, FSel), FScene.MeasOf(4, FSel), FScene.MeasOf(5, FSel)]));
    end;
end;

procedure TCoatingForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I, K: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('coating', '.csv');
  L := TStringList.Create;
  try
    L.Add('window,truth_um,R1_flat,R2_line,R3_beer,R4_median,R5_foreign');
    for K := 0 to 5 do
      L.Add(Format('W%d,%.2f,%.3f,%.3f,%.3f,%.3f,%.3f', [K + 1, FScene.TrueOf(K),
        FScene.MeasOf(1, K), FScene.MeasOf(2, K), FScene.MeasOf(3, K),
        FScene.MeasOf(4, K), FScene.MeasOf(5, K)]));
    L.Add('');
    for I := 1 to 5 do
      L.Add(Format('%s,%s,%.4f,%.4f,%.3f,%.3f,%.0f', [FScene.RouteOf(I).Key,
        FScene.RouteOf(I).Name, FScene.RouteOf(I).Mae, FScene.RouteOf(I).Bias,
        FScene.RouteOf(I).Out, FScene.RouteOf(I).False_, FScene.RouteOf(I).Bill]));
    DemoWriteCsv(Fn, L);
    UpdateStatus('六个窗已写到 CSV');
  finally
    L.Free;
  end;
end;

procedure TCoatingForm.BtnAboutClick(Sender: TObject);
var
  S: TCoatingScene;
  I, OutN: Integer;
  T: string;
begin
  S := FScene;
  T := '';
  OutN := 0;
  for I := 0 to 5 do
    if Abs(S.TrueOf(I) - 52) > 0.8 then
      begin
        Inc(OutN);
        T := T + Format('W%d(%.2f) ', [I + 1, S.TrueOf(I)]);
      end;
  ShowMessage('演示 358 ／ 极片涂布面密度：带子是本程序自己做的。1200x320 的灰度图，'
    + '六个窗各 200 px，干膜厚度按 52.3 到 53.05 um 排好，光学上用 Beer-Lambert'
    + '衰减（每微米 0.010 的自然对数），再乘上一条中间亮、两头暗 2.5% 的灯；'
    + '同一张带子还做了一份没有涂层的裸箔，供后四条路线做归一化。'
    + sLineBreak + sLineBreak
    + '所以"真值"不是估计值。公差不看绝对值，看六个窗彼此差多少：52 加减 0.8 um。'
    + Format('这一卷里真的有 %d 个窗越线：%s。', [OutN, T])
    + sLineBreak + sLineBreak
    + Format('R1 用整幅一个平均灯值平场，等于不承认中间亮两头暗。两端它读高、中间读低：'
      + 'W1 真值 %.2f，它读 %.2f，凭这一点就多停一次线；W4 真值 %.2f，它读 %.2f，'
      + '该停的那一次它放过去了——它错在两头差一个百分点，不在某一点上。',
      [S.TrueOf(0), S.MeasOf(1, 0), S.TrueOf(3), S.MeasOf(1, 3)])
    + sLineBreak + sLineBreak
    + Format('R2 用裸箔归一化，再拿一个 52 um 的标样拉一条过零的直线。这个厚度区间里'
      + '透射和厚度本来就不是直线，于是它整体读低约 %.2f um：三个越线窗全部落进公差，'
      + '一条都没报。', [Abs(S.RouteOf(2).Bias)])
    + sLineBreak + sLineBreak
    + Format('R3 做同一件事，但把直线换成对数：%.3f um，三个越线窗一个不漏。'
      + 'R4 只把窗口里的平均换成中位，%.3f um——中位数在这里不赚任何东西，'
      + '噪声本来就被一万六千个像素平均掉了，中位数只买到抗几个坏点。',
      [S.RouteOf(3).Mae, S.RouteOf(4).Mae])
    + sLineBreak + sLineBreak
    + Format('R5 的公式和 R3 一模一样，只是吸收系数借了另一种浆料的、低了 8%%，'
      + '于是整体读高 %s um，六个窗全报越线，每卷停六次线。', [SignedF(S.RouteOf(5).Bias)])
    + sLineBreak + sLineBreak
    + Format('钱：一卷六个窗，报一个窗停一次线调模 1400 元，漏掉一个越线窗赔 6000 元，'
      + '一年 240 卷。%s 一年 %.0f 万，%s 一年 %.0f 万，选 %s 一年省 %.0f 万，每卷 %.0f 元。',
      [S.RouteOf(S.BestRoute).Key, S.RouteOf(S.BestRoute).Bill / 10000,
      S.RouteOf(S.WorstRoute).Key, S.RouteOf(S.WorstRoute).Bill / 10000,
      S.RouteOf(S.BestRoute).Key, S.GainPerYear / 10000, S.GainPerPart])
    + sLineBreak + sLineBreak
    + '这个 demo 想说的不是"要用对数"。是：一个百分点的灯，在这个厚度上就是一微米的膜；'
    + '灯不平，尺子就跟着不平，而那把尺子正好卡在公差边上——'
    + '最贵的一条路线不是最不准的，是那个"整体差两成、但每一个都刚好在公差里"的。');
end;

procedure TCoatingForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TCoatingForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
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

function TCoatingForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TCoatingForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TCoatingForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TCoatingForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPart.Invalidate;
  PaintHeat.Invalidate;
  PaintPart.Update;
  PaintHeat.Update;
end;

end.
