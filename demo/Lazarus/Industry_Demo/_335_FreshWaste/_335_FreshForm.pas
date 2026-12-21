unit _335_FreshForm;

{

  Window for demo 335 - fresh food shrinkage (LCL).

  Ported from S:\Industry_Demo\_335_FreshWaste\_335_FreshForm.pas.

  The left card is a slope chart and nothing else: the same five faults on two
  vertical rulers - one ordered by money lost, one ordered by money that can be
  got back.  Where the lines cross, the action order changes.  That crossing is
  the whole argument, so it gets the picture rather than a table.

  The right card is the action list, in the order you would actually do it,
  with the payback days and the landing rate.

      header
      KPI strip (loss / recoverable / first action / landing rate)
      +----------------------------+----------------------+
      | slope: money vs reach      | action list + gauge  |
      +----------------------------+----------------------+
      bottom: sort emphasis, export, about

  Port notes:
    * the drawing code is the source's, coordinate for coordinate, so the
      preview can be compared pixel for pixel;
    * `Min`/`Max` are spelled `Math.Min`/`Math.Max` and the literal is written
      as `1.0`, otherwise FPC cannot choose between the Integer and Double
      overloads;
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
  _335_FreshScene;

type
  TFreshForm = class(TForm)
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
    FScene: TFreshScene;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FByMoney: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawSlope(const C: TCanvas; const W, H: Integer);
    procedure DrawAction(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  FreshForm335: TFreshForm;

implementation

{$R *.lfm}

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

function Pick(const ATest: Boolean; const AYes, ANo: TColor): TColor;
begin
  if ATest then Result := AYes else Result := ANo;
end;

procedure TFreshForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('335 fresh waste');

  CDesk := C_(232, 234, 232);
  CCard := C_(255, 255, 255);
  CRule := C_(212, 213, 208);
  CInk := C_(32, 33, 31);
  CMuted := C_(116, 117, 112);
  CRed := C_(174, 56, 44);
  CGreen := C_(34, 104, 72);
  CBlue := C_(40, 74, 126);
  CAmber := C_(184, 130, 34);

  FScene := TFreshScene.Create;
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

  Caption := '335 损耗台 — 钱最多的那项，不一定是先做的那项';
  LblTitle.Caption := '损 耗 台';
  LblSub.Caption := '335 · 12 家生鲜店 · 21.76 万元/月 · 两条排序，看线在哪里交叉';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '两 条 排 序';
  LblPhotoTag.Caption := '左按损失金额排，右按可回收金额排；线交叉的地方就是该改主意的地方';
  LblCheckTitle.Caption := '行 动 单';
  LblCheckTag.Caption := '按可回收排，带回本天数与落地后的损耗率';

  LblPickCap.Caption := '看哪条';
  BtnExport.Caption := '导出行动单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('按可回收（该这么排）');
  ComboPick.Items.Add('按损失金额（容易这么排）');
end;

procedure TFreshForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TFreshForm.FormShow(Sender: TObject);
begin
  { A combo box cannot take its index in FormCreate: in an LCL process that
    reaches the widget and dies with EOSError 6 (defect #19). }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先看两条线怎么交叉：7.40 万那项排到了第二');
end;

procedure TFreshForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves; the click sweep can
    only be stopped by closing the window, so this is its last picture. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TFreshForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TFreshForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，两条竖尺按新高度重排');
  FReady := True;
end;

procedure TFreshForm.Layout;
var
  W: Integer;
begin
  { four KPI cells share one row; the slope card keeps 60 % of the body and the
    action card gets the rest - the clamps are the source's }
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
  if CardPhoto.Width > W - 380 then CardPhoto.Width := W - 380;
  if CardPhoto.Width < 320 then CardPhoto.Width := 320;
end;

procedure TFreshForm.UpdateKpi;
var
  S: TFreshScene;
begin
  S := FScene;
  Cap1.Caption := '月 损 耗';
  Val1.Caption := FormatFloat('0.00', S.LeftYuan + S.RecoverSum);
  Det1.Caption := '万元，占销售额 6.8%';

  Cap2.Caption := '可 回 收';
  Val2.Caption := FormatFloat('0.00', S.RecoverSum);
  Det2.Caption := '万元/月，一年 ' + FormatFloat('0', S.AnnualSave) + ' 万';

  Cap3.Caption := '先 做 哪 项';
  Val3.Caption := S.Item(S.FirstAction).Name;
  Det3.Caption := '回收 ' + FormatFloat('0.00', S.Item(S.FirstAction).Recover)
    + ' 万，' + IntToStr(S.Item(S.FirstAction).PaybackDays) + ' 天回本';

  Cap4.Caption := '落 地 后';
  Val4.Caption := FormatFloat('0.00', S.LeftRate) + '%';
  Det4.Caption := '良性线 3.2%，刚好压过去';
end;

procedure TFreshForm.UpdateStatus(const ANote: string);
var
  S: TFreshScene;
begin
  S := FScene;
  LblStatus.Caption := Format('损耗 %.2f 万（6.8%%）／ 可回收 %.2f 万 ／ 先做 %s ／ 落地 %.2f%% ｜ %s',
    [S.LeftYuan + S.RecoverSum, S.RecoverSum, S.Item(S.FirstAction).Name,
     S.LeftRate, ANote]);
end;

{ ------------------------------------------------------------------ slope }

procedure TFreshForm.DrawSlope(const C: TCanvas; const W, H: Integer);
var
  S: TFreshScene;
  LeftX, RightX, TopY, BotY, Step, R, Idx, Y1, Y2: Integer;
  MaxAmt, Pct: Double;
  It: TFwItem;
  IsCross: Boolean;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '同五类损失，两条竖尺', 9, CInk, True);
  Say(C, 14, 24, '左：按损失金额排队　右：按"钱能拿回来多少"排队　灰线是同一个项目', 8,
    CMuted);

  LeftX := W div 4;
  RightX := W - W div 4;
  TopY := 70;
  BotY := H - 46;
  if BotY - TopY < 120 then BotY := TopY + 120;
  Step := (BotY - TopY) div (FwKinds - 1);

  Say(C, LeftX - 40, TopY - 30, '按金额', 8, CMuted, True);
  Say(C, RightX - 46, TopY - 30, '按可回收', 8, CMuted, True);
  Seg(C, LeftX, TopY - 14, LeftX, BotY + 8, C_(214, 214, 208));
  Seg(C, RightX, TopY - 14, RightX, BotY + 8, C_(214, 214, 208));

  MaxAmt := 0;
  for Idx := 0 to FwKinds - 1 do
    if S.Item(Idx).Amount > MaxAmt then MaxAmt := S.Item(Idx).Amount;

  { the lines first, so the labels sit on top of them }
  for Idx := 0 to FwKinds - 1 do
    begin
      R := 0;
      while (R < FwKinds - 1) and (S.ByAmount(R) <> Idx) do Inc(R);
      Y1 := TopY + R * Step;
      R := 0;
      while (R < FwKinds - 1) and (S.ByRecover(R) <> Idx) do Inc(R);
      Y2 := TopY + R * Step;
      { the one that drops a rank is the reason the chart exists: it is the
        only red line in the picture }
      IsCross := (S.Item(Idx).Name = '该降未降');
      Seg(C, LeftX, Y1, RightX, Y2, Pick(IsCross, CRed, C_(190, 190, 184)),
        Pick(IsCross, 2, 1));
    end;

  for R := 0 to FwKinds - 1 do
    begin
      Idx := S.ByAmount(R);
      It := S.Item(Idx);
      Y1 := TopY + R * Step;
      Pct := It.Amount / MaxAmt;
      C.Brush.Color := Pick(It.Name = '该降未降', CRed, CBlue);
      C.Brush.Style := bsSolid;
      C.Pen.Color := CCard;
      { the dot size carries the amount: the biggest line item gets the
        biggest dot on the money ruler }
      C.Ellipse(LeftX - 4 - Round(4 * Pct), Y1 - 4 - Round(4 * Pct),
        LeftX + 4 + Round(4 * Pct), Y1 + 4 + Round(4 * Pct));
      SayNum(C, LeftX - 14, Y1 - 8, FormatFloat('0.00', It.Amount), 8, CInk, True);
      Say(C, LeftX - 60, Y1 - 8, It.Name, 8, CInk);

      Idx := S.ByRecover(R);
      It := S.Item(Idx);
      Y2 := TopY + R * Step;
      C.Brush.Color := Pick(It.Name = '该降未降', CRed, CBlue);
      C.Ellipse(RightX - 5, Y2 - 5, RightX + 5, Y2 + 5);
      Say(C, RightX + 12, Y2 - 8, It.Name, 8, CInk);
      SayNum(C, RightX + 10 + C.TextWidth(It.Name) + 46, Y2 - 8,
        FormatFloat('0.00', It.Recover), 8, CMuted);
    end;

  C.Brush.Style := bsClear;
  Say(C, 14, H - 24, '最大的那项（7.40 万）只够得着一半，于是从第一掉到第二；这一跌就是这张图的意思。',
    8, CAmber);
end;

{ ----------------------------------------------------------------- action }

procedure TFreshForm.DrawAction(const C: TCanvas; const W, H: Integer);
var
  S: TFreshScene;
  R, Idx, Y, BarW, Fill, GaugeY: Integer;
  It: TFwItem;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '行动单（按可回收排）', 9, CInk, True);
  Say(C, 14, 24, '回本天数决定顺序：一天回本的，今天下午就能做', 8, CMuted);

  Y := 50;
  for R := 0 to FwKinds - 1 do
    begin
      { the list stops before it would run into the gauge, and that cut is the
        source's: the card scrolls nothing }
      if Y + 46 > H - 96 then Break;
      Idx := S.ByRecover(R);
      It := S.Item(Idx);
      Say(C, 14, Y, IntToStr(R + 1) + '.', 9, CMuted, True);
      Say(C, 30, Y, It.Name, 9,
        Pick(R = 0, CRed, CInk), True);
      SayNum(C, W - 14, Y, FormatFloat('0.00', It.Recover) + ' 万', 8, CInk);
      Say(C, 30, Y + 18, Format('损失 %.2f 万 × 可达 %.0f%% ／ 回本 %d 天 ／ %s',
        [It.Amount, It.Reach * 100, It.PaybackDays, It.Why]), 7, CMuted);
      BarW := W - 44;
      Box(C, 30, Y + 34, 30 + BarW, Y + 39, C_(238, 238, 233));
      Fill := Round(BarW * Math.Min(1.0, It.Recover / 4.5));
      Box(C, 30, Y + 34, 30 + Fill, Y + 39,
        Pick(R = 0, CRed, Pick(R = 1, CAmber, C_(150, 160, 178))));
      Inc(Y, 52);
    end;

  { the landing gauge: 6.8 down to 3.13, against the 3.2 line }
  GaugeY := H - 84;
  if GaugeY < Y + 10 then GaugeY := Y + 10;
  Seg(C, 14, GaugeY - 8, W - 14, GaugeY - 8, CRule);
  Say(C, 14, GaugeY, '落地：6.80% → ' + FormatFloat('0.00', S.LeftRate) + '%', 9,
    CInk, True);
  BarW := W - 28;
  Box(C, 14, GaugeY + 22, 14 + BarW, GaugeY + 34, C_(238, 238, 233));
  Fill := Round(BarW * Math.Min(1.0, S.LeftRate / 7));
  Box(C, 14, GaugeY + 22, 14 + Fill, GaugeY + 34,
    Pick(S.LeftRate < 3.2, CGreen, CAmber));
  { the good line at 3.2% of a 7% scale, and the bar is drawn under it so the
    comparison is by eye, not by reading two numbers }
  Fill := 14 + Round(BarW * 3.2 / 7);
  Seg(C, Fill, GaugeY + 18, Fill, GaugeY + 38, CInk, 2);
  Say(C, Fill + 3, GaugeY + 38, '良性线 3.2%', 7, CInk);
  SayNum(C, 14 + BarW, GaugeY + 38, FormatFloat('0.00', S.LeftRate) + '%', 7,
    Pick(S.LeftRate < 3.2, CGreen, CAmber), True);
end;

procedure TFreshForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  { A paint handler that raises would leave a blank card and no explanation;
    this is the explanation. }
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TFreshForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawSlope(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TFreshForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawAction(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TFreshForm.ComboPickChange(Sender: TObject);
begin
  { The picture always shows both rulers; the picker only decides which ranking
    the status line argues for - the source behaves the same way. }
  FByMoney := ComboPick.ItemIndex = 1;
  PaintPhoto.Invalidate;
  if FByMoney then
    UpdateStatus('按金额排：7.40 万那项在第一，可它只够得着一半')
  else
    UpdateStatus('按可回收排：改价排第一，4.41 万，一天回本');
end;

procedure TFreshForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  R, Idx: Integer;
  It: TFwItem;
  FileName: string;
begin
  { the action list, in the order you would actually work it }
  FileName := DemoOutFile('actions', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('order,name,amount_wan,reach,recover_wan,payback_days,why');
    for R := 0 to FwKinds - 1 do
      begin
        Idx := FScene.ByRecover(R);
        It := FScene.Item(Idx);
        Lines.Add(Format('%d,%s,%.2f,%.2f,%.2f,%d,%s', [R + 1, It.Name, It.Amount,
          It.Reach, It.Recover, It.PaybackDays, It.Why]));
      end;
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TFreshForm.BtnAboutClick(Sender: TObject);
var
  S: TFreshScene;
begin
  S := FScene;
  ShowMessage('演示 335 ／ 生鲜损耗：一个总损耗率拆成五类，两条排序'
    + sLineBreak + sLineBreak
    + '为什么不能直接砍最大那项：订货过多 7.40 万确实是最大一笔，'
    + '但它要靠改订货模型、跑两周数据才见效，够得着的只有一半；'
    + '该降未降 5.88 万，改价当天生效，七成五能拿回来。'
    + sLineBreak + sLineBreak
    + '所以第二张排序才是行动单：金额 × 可达 = 可回收，'
    + '再加上回本天数。一天回本的事，排在一周回本的事前面，'
    + '这不是数学，是排班的常识。'
    + sLineBreak + sLineBreak
    + Format('五项全做完：回收 %.2f 万/月，损耗率从 6.8%% 落到 %.2f%%，'
      + '刚好压过 3.2%% 的良性线，一年 %.0f 万。',
      [S.RecoverSum, S.LeftRate, S.AnnualSave]));
end;

procedure TFreshForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TFreshForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the slope card on the left - two rulers and five lines - and
    that is what the Delphi source captures. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(560, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(420, PaintPhoto.ClientHeight);
    DrawSlope(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TFreshForm.SaveWindow(const AFileName: string): Boolean;
begin
  { A GDI BitBlt of an LCL window comes back black on this machine; the host
    helper draws the form into a bitmap through the widgetset instead. }
  Result := CaptureForm(Self, AFileName);
end;

function TFreshForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TFreshForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TFreshForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
