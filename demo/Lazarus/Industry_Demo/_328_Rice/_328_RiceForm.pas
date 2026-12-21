unit _328_RiceForm;

{

  Window for demo 328 - head rice rate (LCL).

  Ported from S:\Industry_Demo\_328_Rice\_328_RiceForm.pas.

  The bed is a 9x5 spread of grain, so the picture is shown as a board with
  every kernel boxed and the broken ones boxed in red.  Under the board the
  same kernels are counted a second time as a length histogram, six bins of
  8 px: that is what "broken" means - the short bins, not a colour.

      header
      KPI strip (rate / whole / broken / verdict)
      +--------------------------------+----------------------+
      | board + six-bin length histogram| contract gauge       |
      |                                 | sweep + price rows   |
      +--------------------------------+----------------------+

  Port notes:
    * the bed is 800x340 grey bytes; they go into a pf32bit bitmap through a
      TLazIntfImage in B,G,R,A order, because LCL has no TRGBTriple;
    * the cards keep the .dfm's alLeft / alClient pair, Layout only sets
      CardBed.Width, so the align pass and the code agree;
    * the local `Top` of DrawBed is `BarTop`, since a method local may not share
      a name with TControl.Top in objfpc mode;
    * the picker starts on the contract the scene settled on (index 0) and is
      set in FormShow behind FSilent (defect #19).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _328_RiceScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  TRicePx = packed record B, G, R, A: Byte; end;
  TRiceRow = array[0..RcW - 1] of TRicePx;
  PRiceRow = ^TRiceRow;

  TRiceForm = class(TForm)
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
    CardBed: TPanel;
    LblBedTitle: TLabel;
    LblBedTag: TLabel;
    PaintBed: TPaintBox;
    CardMoney: TPanel;
    LblMoneyTitle: TLabel;
    LblMoneyTag: TLabel;
    PaintMoney: TPaintBox;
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
    procedure PaintBedPaint(Sender: TObject);
    procedure PaintMoneyPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TRiceScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FBmp: TBitmap;
    procedure BuildBitmap;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawBed(const C: TCanvas; const W, H: Integer);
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
  RiceForm328: TRiceForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_328_Rice';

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

{ The bed: 800x340 grey bytes become a bitmap through an intf image. }
procedure FillRice(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PRiceRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> RcW) or (ABmp.Height <> RcH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(RcW, RcH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to RcH - 1 do
      begin
        Row := PRiceRow(Img.GetDataLineStart(YY));
        for XX := 0 to RcW - 1 do
          begin
            VV := Q^;
            Inc(Q);
            Row^[XX].R := VV;
            Row^[XX].G := VV;
            Row^[XX].B := VV;
            Row^[XX].A := 255;
          end;
      end;
    ABmp.LoadFromIntfImage(Img);
  finally
    Img.Free;
  end;
end;

procedure TRiceForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('328 head rice rate');
  FOutDir := DemoExeDir;

  CDesk := C_(233, 235, 231);
  CCard := C_(255, 255, 255);
  CRule := C_(213, 214, 208);
  CInk := C_(32, 34, 30);
  CMuted := C_(116, 118, 111);
  CRed := C_(178, 62, 44);
  CGreen := C_(36, 104, 66);
  CBlue := C_(46, 74, 122);
  CAmber := C_(184, 132, 36);

  FScene := TRiceScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FBmp := TBitmap.Create;
  FBmp.PixelFormat := pf32bit;
  FBmp.SetSize(RcW, RcH);
  if FFatal = '' then BuildBitmap;

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardBed.Color := CCard;
  CardMoney.Color := CCard;

  Caption := '328 米样台 — 碎了的米粒是短的，不是小的';
  LblTitle.Caption := '米 样 台';
  LblSub.Caption := '328 · 稻谷收购 · 一张米床照片，数出整精米率，再折成一天的差价';
  BtnClose.Caption := '关闭';

  LblBedTitle.Caption := '米 床';
  LblBedTag.Caption := '白米摊在浅色纸上；蓝框整粒、红框碎粒，下方是按长度重新数的六档';
  LblMoneyTitle.Caption := '计 价';
  LblMoneyTag.Caption := '整精米率对合同、对车、对天';

  LblPickCap.Caption := '合同口径';
  BtnExport.Caption := '导出分级单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add(FScene.ProfileName(0));
  ComboPick.Items.Add(FScene.ProfileName(1));
  ComboPick.Items.Add(FScene.ProfileName(2));
end;

procedure TRiceForm.FormDestroy(Sender: TObject);
begin
  FBmp.Free;
  FScene.Free;
end;

procedure TRiceForm.BuildBitmap;
begin
  FillRice(FBmp, FScene.ImagePtr);
end;

procedure TRiceForm.FormShow(Sender: TObject);
begin
  { The picker starts on the contract the scene settled on, set here and not in
    FormCreate (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := FScene.Profile;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('按合同 85% 先判一次');
end;

procedure TRiceForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TRiceForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TRiceForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintBed.Invalidate;
  PaintMoney.Invalidate;
  if FReady then UpdateStatus('窗口变了，米床按新宽度重铺');
  FReady := True;
end;

procedure TRiceForm.Layout;
var
  W: Integer;
begin
  { The cells are not aligned in this window: the width is quartered and the
    left edges are walked, so the four stay in one row without an alLeft chain. }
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
  CardBed.Width := W * 66 div 100;
  if CardBed.Width < 600 then CardBed.Width := 600;
  if CardBed.Width > W - 300 then CardBed.Width := W - 300;
  if CardBed.Width < 360 then CardBed.Width := 360;
end;

procedure TRiceForm.UpdateKpi;
var
  R: TRcRec;
begin
  R := FScene.Rec;
  Cap1.Caption := '整精米率';
  Val1.Caption := FormatFloat('0.0', R.RatePct) + '%';
  Det1.Caption := Format('%d / %d 粒', [R.WholeCount, R.Blobs]);

  Cap2.Caption := '碎 米';
  Val2.Caption := IntToStr(R.BrokenCount) + ' 粒';
  Det2.Caption := FormatFloat('0', R.RatePct * 0 + R.BrokenCount * 100.0
    / Math.Max(1, R.Blobs)) + '% 的粒是碎的';

  Cap3.Caption := '对合同缺口';
  Val3.Caption := FormatFloat('0.0', R.GapPct) + ' 点';
  Det3.Caption := '每天约 ' + FormatFloat('0', R.DayYuan) + ' 元';

  Cap4.Caption := '判定';
  Val4.Caption := R.Verdict;
  Det4.Caption := FScene.ProfileName(FScene.Profile) + '：阈 '
    + FormatFloat('0.0', FScene.Target(FScene.Profile)) + '%';
end;

procedure TRiceForm.UpdateStatus(const ANote: string);
var
  R: TRcRec;
begin
  R := FScene.Rec;
  LblStatus.Caption := Format('整精米率 %.1f%%（%d/%d）／ 均长 %.1f px=%.2f mm ／ '
    + '阈 %.0f ｜ 暗占 %.1f%% ／ %s —— %s',
    [R.RatePct, R.WholeCount, R.Blobs, R.MeanLen, R.MeanLen * RcMMPerPx,
     R.Threshold, R.DarkFrac * 100, R.Verdict, ANote]);
end;

{ ------------------------------------------------------------------ the board }

procedure TRiceForm.DrawBed(const C: TCanvas; const W, H: Integer);
var
  BM, BH, X0, Y0, SW, SH, I, Bx, By, Bw, KbH, PlotY, PlotH, K, BinX, BinW,
    HMax, V, BarTop: Integer;
  Sc: Double;
  P: TRcBlob;
  R: TRcRec;
begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Rec;
  PlotH := H * 34 div 100;
  BM := 14;
  BH := H - PlotH - BM - 42;
  if BH < 60 then Exit;

  SW := W - 28;
  SH := Round(SW * RcH / RcW);
  if SH > BH then
    begin
      SH := BH;
      SW := Round(SH * RcW / RcH);
    end;
  X0 := 14;
  Y0 := 26;
  C.StretchDraw(Rect(X0, Y0, X0 + SW, Y0 + SH), FBmp);
  C.Brush.Style := bsClear;
  C.Pen.Color := CRule;
  C.Rectangle(X0 - 1, Y0 - 1, X0 + SW + 1, Y0 + SH + 1);

  Sc := SW / RcW;
  for I := 0 to R.Blobs - 1 do
    begin
      P := FScene.BlobAt(I);
      Bx := X0 + Round(P.X0 * Sc);
      By := Y0 + Round(P.Y0 * Sc);
      Bw := Math.Max(3, Round((P.X1 - P.X0 + 1) * Sc));
      KbH := Math.Max(3, Round((P.Y1 - P.Y0 + 1) * Sc));
      C.Pen.Color := Pick(P.Whole, CBlue, CRed);
      C.Pen.Width := 1;
      C.Brush.Style := bsClear;
      C.Rectangle(Bx - 1, By - 1, Bx + Bw + 1, By + KbH + 1);
    end;

  Say(C, X0, 4, '白米 ' + IntToStr(R.Blobs) + ' 粒', 8, CInk, True);
  Say(C, X0 + 120, 4, '蓝 = 整粒 ' + IntToStr(R.WholeCount), 8, CBlue, True);
  Say(C, X0 + 240, 4, '红 = 碎粒 ' + IntToStr(R.BrokenCount), 8, CRed, True);
  Say(C, X0 + SW - 150, 4, '0.15 mm/px', 8, CMuted);

  { six bins under the board }
  PlotY := Y0 + SH + 26;
  { Source defect, fixed here and recorded in the README: the Delphi window ends
    this block with "if PlotY + PlotH > H - 6 then Exit", and that test is what
    kept the six bins off the screen.  The photo budget above (H - PlotH - BM -
    42) lets the photo grow two pixels past the room the plot needs, so measured
    at H=640 the plot lands at 419..636 against a limit of 634 and the whole
    histogram - the point of the card - is dropped at every window size.  Fit the
    plot, and the two label rows under it, into the room that is left instead of
    dropping them; the photo keeps the size the VCL window gives it. }
  if PlotY + PlotH > H - BM - 26 then
    PlotH := H - BM - 26 - PlotY;
  if PlotH < 40 then Exit;
  HMax := 1;
  for K := 0 to RcBins - 1 do
    if R.HistWhole[K] + R.HistBroken[K] > HMax then
      HMax := R.HistWhole[K] + R.HistBroken[K];
  BinW := (SW - 60) div RcBins;
  Say(C, X0, PlotY - 16, '按长度重数一遍（每档 8 px）', 8, CMuted);
  for K := 0 to RcBins - 1 do
    begin
      BinX := X0 + 30 + K * BinW;
      Box(C, BinX, PlotY, BinX + BinW - 8, PlotY + PlotH, C_(243, 243, 240));
      V := R.HistBroken[K];
      BarTop := PlotY + PlotH - Round(PlotH * V / HMax);
      if V > 0 then Box(C, BinX, BarTop, BinX + BinW - 8, PlotY + PlotH, CRed);
      V := R.HistWhole[K];
      if V > 0 then
        Box(C, BinX, BarTop - Round(PlotH * V / HMax), BinX + BinW - 8, BarTop, CBlue);
      SayNum(C, BinX + (BinW - 8) div 2, PlotY + PlotH + 3,
        IntToStr(R.HistWhole[K] + R.HistBroken[K]), 8, CMuted);
      SayNum(C, BinX + (BinW - 8) div 2, PlotY + PlotH + 15,
        FormatFloat('0', K * RcBinW + 4), 7, CMuted);
    end;
  { the cut at 0.72 of the reference length.  The source labels it at PlotY - 14,
    left aligned to the right of the rule, which is exactly where the tall whole
    bins are, so the text lands on the bars; the port right aligns the same text
    to the short side of the rule, where nothing is drawn. }
  K := Round(RcRefLen * RcWholeFrac / RcBinW);
  Seg(C, X0 + 30 + K * BinW - 4, PlotY - 4, X0 + 30 + K * BinW - 4,
    PlotY + PlotH + 2, CAmber, 2);
  SayNum(C, X0 + 30 + K * BinW - 8, PlotY - 14, '判整粒 ≥29 px', 7, CAmber, True);
end;

{ ------------------------------------------------------------------- pricing }

procedure TRiceForm.DrawMoney(const C: TCanvas; const W, H: Integer);
var
  R: TRcRec;
  Y, BarW, Fill, TickX, K, Px, Py, X, ChartX, ChartW, ChartH: Integer;
  MinR, MaxR: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Rec;

  Say(C, 16, 10, '合 同 刻 度', 9, CInk, True);
  Seg(C, 14, 28, W - 14, 28, CRule);

  Say(C, 16, 36, FormatFloat('0.0', R.RatePct) + '%', 26,
    Pick(R.VerdictIdx = 0, CGreen, CRed), True);
  SayNum(C, W - 16, 40, '合同 ' + FormatFloat('0', FScene.Target(FScene.Profile))
    + '%', 9, CMuted);

  { the gauge: 60..100 percent }
  Y := 78;
  BarW := W - 32;
  Fill := Round(BarW * (R.RatePct - 60) / 40);
  if Fill < 0 then Fill := 0;
  if Fill > BarW then Fill := BarW;
  Box(C, 16, Y, 16 + BarW, Y + 14, C_(238, 238, 233));
  Box(C, 16, Y, 16 + Fill, Y + 14, Pick(R.VerdictIdx = 0, CGreen, CRed));
  TickX := 16 + Round(BarW * (FScene.Target(FScene.Profile) - 60) / 40);
  Seg(C, TickX, Y - 4, TickX, Y + 18, CInk, 2);
  Say(C, 16, Y + 18, '60%', 7, CMuted);
  SayNum(C, 16 + BarW, Y + 18, '100%', 7, CMuted);

  Y := Y + 42;
  Say(C, 16, Y, '缺 口 折 价', 9, CInk, True);
  Y := Y + 20;
  Say(C, 16, Y, '每车 30 吨 × 12 元/点', 8, CMuted);
  SayNum(C, W - 16, Y, FormatFloat('0', R.TruckYuan) + ' 元', 10, CInk, True);
  Y := Y + 20;
  Say(C, 16, Y, '每天 20 车', 8, CMuted);
  SayNum(C, W - 16, Y, FormatFloat('0', R.DayYuan) + ' 元', 10, CRed, True);
  Y := Y + 24;

  Box(C, 14, Y, W - 14, Y + 32,
    Pick(R.VerdictIdx = 0, C_(237, 245, 239),
      Pick(R.VerdictIdx = 1, C_(250, 246, 232), C_(251, 236, 233))));
  Say(C, 24, Y + 7, R.Verdict, 12,
    Pick(R.VerdictIdx = 0, CGreen, Pick(R.VerdictIdx = 1, CAmber, CRed)), True);

  { the sweep: where the reading stops holding }
  Y := Y + 42;
  ChartH := 54;
  if Y + ChartH + 30 > H then Exit;
  Say(C, 16, Y, '阈 值 扫 一 遍（横轴灰度，纵轴整精米率）', 8, CInk, True);
  ChartX := 16;
  ChartW := W - 32;
  Y := Y + 16;
  Box(C, ChartX, Y, ChartX + ChartW, Y + ChartH, C_(247, 247, 244));
  MinR := 1e9;
  MaxR := -1;
  for K := 0 to RcSweepN - 1 do
    begin
      if FScene.SweepR(K) < MinR then MinR := FScene.SweepR(K);
      if FScene.SweepR(K) > MaxR then MaxR := FScene.SweepR(K);
    end;
  if MaxR - MinR < 5 then
    begin
      MaxR := MinR + 5;
    end;
  C.Pen.Color := CBlue;
  C.Pen.Width := 2;
  for K := 0 to RcSweepN - 1 do
    begin
      Px := ChartX + 4 + Round((ChartW - 8) * K / (RcSweepN - 1));
      Py := Y + ChartH - 4 - Round((ChartH - 8) * (FScene.SweepR(K) - MinR)
        / (MaxR - MinR));
      if K = 0 then C.MoveTo(Px, Py) else C.LineTo(Px, Py);
    end;
  C.Pen.Width := 1;
  X := ChartX + 4 + Round((ChartW - 8) * 6 / (RcSweepN - 1));
  Seg(C, X, Y + 2, X, Y + ChartH - 2, C_(200, 200, 194));
  Say(C, ChartX + 4, Y + ChartH + 2, FormatFloat('0', FScene.SweepT(0)), 7, CMuted);
  SayNum(C, ChartX + ChartW, Y + ChartH + 2,
    FormatFloat('0', FScene.SweepT(RcSweepN - 1)), 7, CMuted);
  Say(C, 16, Y + ChartH + 16, '中间那段是平的，说明读数不吃阈值；两头才塌。', 8,
    CMuted);
end;

procedure TRiceForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TRiceForm.PaintBedPaint(Sender: TObject);
begin
  try
    DrawBed(PaintBed.Canvas, PaintBed.ClientWidth, PaintBed.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintBed.Canvas, PaintBed.ClientWidth, PaintBed.ClientHeight,
        E.ClassName + ': ' + E.Message);
  end;
end;

procedure TRiceForm.PaintMoneyPaint(Sender: TObject);
begin
  try
    DrawMoney(PaintMoney.Canvas, PaintMoney.ClientWidth, PaintMoney.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintMoney.Canvas, PaintMoney.ClientWidth,
        PaintMoney.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure TRiceForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FScene.SetProfile(ComboPick.ItemIndex);
  PaintBed.Invalidate;
  PaintMoney.Invalidate;
  UpdateKpi;
  UpdateStatus('换了合同口径，同一床米另一个结论');
end;

procedure TRiceForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  R: TRcRec;
  FileName: string;
begin
  FileName := DemoOutFile('head_rice', '.csv');
  R := FScene.Rec;
  Lines := TStringList.Create;
  try
    Lines.Add('threshold,otsu,blobs,whole,broken,rate_pct,mean_len_px,'
      + 'min_len_px,max_len_px,gap_points,truck_yuan,day_yuan,profile,verdict');
    Lines.Add(Format('%.1f,%.1f,%d,%d,%d,%.2f,%.2f,%.2f,%.2f,%.2f,%.1f,%.1f,%s,%s',
      [R.Threshold, R.Otsu, R.Blobs, R.WholeCount, R.BrokenCount, R.RatePct,
       R.MeanLen, R.MinLen, R.MaxLen, R.GapPct, R.TruckYuan, R.DayYuan,
       FScene.ProfileName(FScene.Profile), R.Verdict]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TRiceForm.BtnAboutClick(Sender: TObject);
var
  R: TRcRec;
begin
  R := FScene.Rec;
  ShowMessage('演示 328 ／ 稻谷收购·整精米率' + sLineBreak + sLineBreak
    + Format('这一床 %d 粒，整粒 %d、碎粒 %d，整精米率 %.1f%%。'
      + 'Otsu 阈落在 %.1f，米 150、纸 236。', [R.Blobs, R.WholeCount,
      R.BrokenCount, R.RatePct, R.Otsu])
    + sLineBreak + sLineBreak
    + '为什么不用"面积小就算碎"：碎粒和整粒的宽度一样，只是短。'
    + '所以量的是协方差椭圆的长轴——4 倍根号最大特征值，'
    + '整粒落在 37~45 px，碎粒落在 13~28 px，中间是空的。'
    + sLineBreak + sLineBreak
    + Format('缺口 %.1f 点 × 30 吨 × 12 元 = 每车 %.0f 元，20 车一天 %.0f 元。',
      [R.GapPct, R.TruckYuan, R.DayYuan])
    + sLineBreak + sLineBreak
    + '阈值扫描在中间 30 个灰阶上是平的，两头才塌；'
    + '这说明读数来自米本身，不是来自我挑的那个数。');
end;

procedure TRiceForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TRiceForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the pricing card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintMoney.ClientWidth);
    Bmp.Height := Math.Max(400, PaintMoney.ClientHeight);
    DrawMoney(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TRiceForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TRiceForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TRiceForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TRiceForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintBed.Invalidate;
  PaintMoney.Invalidate;
  PaintBed.Update;
  PaintMoney.Update;
end;

end.
