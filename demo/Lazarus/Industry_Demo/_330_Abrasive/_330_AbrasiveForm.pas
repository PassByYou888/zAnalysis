unit _330_AbrasiveForm;

{

  Window for demo 330 - coated abrasive grit (LCL).

  Ported from S:\Industry_Demo\_330_Abrasive\_330_AbrasiveForm.pas.

  The patch is a field of small grains, so the left card shows the patch with
  every grain circled, and under it a percentile ruler: one horizontal axis in
  millimetres, the band the job allows shaded, the median as a needle, D10 and
  D90 as end caps.  The right card is the grit card - median, spread, touched
  twins, coverage, verdict - and the cut sweep, because a stated cut has to
  show how far it can move.

      header
      KPI strip (median / D90 / twins / verdict)
      +--------------------------------+----------------------+
      | patch + percentile ruler        | grit card + sweep    |
      +--------------------------------+----------------------+

  Port notes:
    * the patch is 300x240 grey bytes; they go into a pf32bit bitmap through a
      TLazIntfImage in B,G,R,A order, because LCL has no TRGBTriple;
    * the .dfm's alLeft / alClient pair is kept and Layout only sets
      CardPhoto.Width, so the align pass and the code agree;
    * the picker starts on the coarse band the scene settled on (index 0) and is
      set in FormShow behind FSilent (defect #19).

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _330_AbrasiveScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  TAbPx = packed record B, G, R, A: Byte; end;
  TAbRow = array[0..AbW - 1] of TAbPx;
  PAbRow = ^TAbRow;

  TAbrasiveForm = class(TForm)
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
    FScene: TAbrasiveScene;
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
    procedure DrawPatch(const C: TCanvas; const W, H: Integer);
    procedure DrawCard(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  AbrasiveForm330: TAbrasiveForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_330_Abrasive';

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

function VerdictColor(const AIdx: Integer): TColor;
begin
  case AIdx of
    0: Result := CGreen;
    1: Result := CAmber;
  else
    Result := CRed;
  end;
end;

{ The patch: 300x240 grey bytes become a bitmap through an intf image. }
procedure FillAb(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PAbRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> AbW) or (ABmp.Height <> AbH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(AbW, AbH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to AbH - 1 do
      begin
        Row := PAbRow(Img.GetDataLineStart(YY));
        for XX := 0 to AbW - 1 do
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

procedure TAbrasiveForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('330 abrasive grit');
  FOutDir := DemoExeDir;

  CDesk := C_(234, 232, 227);
  CCard := C_(255, 255, 255);
  CRule := C_(213, 211, 205);
  CInk := C_(34, 33, 30);
  CMuted := C_(117, 114, 107);
  CRed := C_(174, 58, 44);
  CGreen := C_(36, 104, 70);
  CBlue := C_(44, 76, 128);
  CAmber := C_(184, 130, 36);

  FScene := TAbrasiveScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FBmp := TBitmap.Create;
  FBmp.PixelFormat := pf32bit;
  FBmp.SetSize(AbW, AbH);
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
  CardPhoto.Color := CCard;
  CardCheck.Color := CCard;

  Caption := '330 砂粒台 — 亮的是砂，不是底';
  LblTitle.Caption := '砂 粒 台';
  LblSub.Caption := '330 · 涂附磨具 · 一张砂面照片量粒度，粘连的两颗算数但不进粒度分布';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '砂 面';
  LblPhotoTag.Caption := '300×240，银砂压在褐底上；蓝圈单粒、红圈是粘在一起的两颗';
  LblCheckTitle.Caption := '粒 度 卡';
  LblCheckTag.Caption := '中位径、D10/D90、覆盖率 —— 一把尺子量到底';

  LblPickCap.Caption := '用途带';
  BtnExport.Caption := '导出粒度单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add(FScene.ProfileName(0));
  ComboPick.Items.Add(FScene.ProfileName(1));
  ComboPick.Items.Add(FScene.ProfileName(2));
end;

procedure TAbrasiveForm.FormDestroy(Sender: TObject);
begin
  FBmp.Free;
  FScene.Free;
end;

procedure TAbrasiveForm.BuildBitmap;
begin
  FillAb(FBmp, FScene.ImagePtr);
end;

procedure TAbrasiveForm.FormShow(Sender: TObject);
begin
  { The picker starts on the coarse band the scene settled on, set here and not
    in FormCreate (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := FScene.Profile;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('先按粗磨带判一次');
end;

procedure TAbrasiveForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TAbrasiveForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TAbrasiveForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，砂面按新宽度重铺');
  FReady := True;
end;

procedure TAbrasiveForm.Layout;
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
  CardPhoto.Width := W * 50 div 100;
  if CardPhoto.Width < 460 then CardPhoto.Width := 460;
  if CardPhoto.Width > W - 380 then CardPhoto.Width := W - 380;
  if CardPhoto.Width < 320 then CardPhoto.Width := 320;
end;

procedure TAbrasiveForm.UpdateKpi;
var
  R: TAbRec;
begin
  R := FScene.Rec;
  Cap1.Caption := '中位径';
  Val1.Caption := FormatFloat('0.00', R.Median * AbMMPerPx) + ' mm';
  Det1.Caption := FormatFloat('0.0', R.Median) + ' px · '
    + IntToStr(R.Blobs) + ' 颗';

  Cap2.Caption := 'D10 / D90';
  Val2.Caption := FormatFloat('0.00', R.D10 * AbMMPerPx) + ' / '
    + FormatFloat('0.00', R.D90 * AbMMPerPx);
  Det2.Caption := '单位 mm，跨度 '
    + FormatFloat('0.00', (R.D90 - R.D10) * AbMMPerPx) + ' mm';

  Cap3.Caption := '粘连两粒';
  Val3.Caption := IntToStr(R.BigCount) + ' 处';
  Det3.Caption := '占 ' + FormatFloat('0.0', R.BadShare * 100)
    + '% ，不进粒度分布';

  Cap4.Caption := '判定';
  Val4.Caption := R.Verdict;
  Det4.Caption := FScene.ProfileName(FScene.Profile);
end;

procedure TAbrasiveForm.UpdateStatus(const ANote: string);
var
  R: TAbRec;
begin
  R := FScene.Rec;
  LblStatus.Caption := Format('中位径 %.2f mm（%.1f px）／ D10 %.2f D90 %.2f ／ '
    + '覆盖 %.1f%% ／ 粘连 %d 处 ／ 阈 %.0f ｜ %s —— %s',
    [R.Median * AbMMPerPx, R.Median, R.D10 * AbMMPerPx, R.D90 * AbMMPerPx,
     R.Cover * 100, R.BigCount, R.Cut, R.Verdict, ANote]);
end;

{ ---------------------------------------------------------------- the patch }

procedure TAbrasiveForm.DrawPatch(const C: TCanvas; const W, H: Integer);
var
  SW, SH, X0, Y0, I, Rad, Cx, Cy, AxisY, AxisX0, AxisW, X, T: Integer;
  Sc, MaxD: Double;
  G: TAbGrain;
  Rec: TAbRec;
  LoMm, HiMm: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  Rec := FScene.Rec;

  SW := W - 28;
  SH := Round(SW * AbH / AbW);
  if SH > H * 52 div 100 then
    begin
      SH := H * 52 div 100;
      SW := Round(SH * AbW / AbH);
    end;
  if SW < 100 then Exit;
  X0 := 14;
  Y0 := 26;
  C.StretchDraw(Rect(X0, Y0, X0 + SW, Y0 + SH), FBmp);
  C.Brush.Style := bsClear;
  C.Pen.Color := CRule;
  C.Rectangle(X0 - 1, Y0 - 1, X0 + SW + 1, Y0 + SH + 1);

  Sc := SW / AbW;
  for I := 0 to FScene.Grains - 1 do
    begin
      G := FScene.GrainAt(I);
      if G.Area < 20 then Continue;
      Cx := X0 + Round(G.Cx * Sc);
      Cy := Y0 + Round(G.Cy * Sc);
      Rad := Math.Max(3, Round(G.Dia * Sc / 2) + 1);
      C.Pen.Color := Pick(G.Big, CRed, CBlue);
      C.Pen.Width := 2;
      C.Brush.Style := bsClear;
      C.Ellipse(Cx - Rad, Cy - Rad, Cx + Rad, Cy + Rad);
      C.Pen.Width := 1;
    end;

  Say(C, X0, 6, IntToStr(Rec.Blobs) + ' 颗，蓝圈单粒，红圈粘在一起',
    8, CMuted);
  SayNum(C, X0 + SW, 6, '0.045 mm/px', 8, CMuted);

  { the percentile ruler under the patch }
  AxisY := Y0 + SH + 46;
  if AxisY + 40 > H then Exit;
  AxisX0 := X0 + 40;
  AxisW := SW - 60;
  MaxD := Rec.D90 * 1.45;
  if MaxD < 12 then MaxD := 12;

  Say(C, X0, AxisY - 34, '粒 径 尺（mm）', 9, CInk, True);
  Box(C, AxisX0, AxisY, AxisX0 + AxisW, AxisY + 8, C_(240, 240, 236));

  { the band the chosen job allows }
  LoMm := FScene.BandLow(FScene.Profile) * AbMMPerPx;
  HiMm := FScene.BandHigh(FScene.Profile) * AbMMPerPx;
  Box(C, AxisX0 + Round(AxisW * LoMm / (MaxD * AbMMPerPx)), AxisY - 6,
    AxisX0 + Round(AxisW * HiMm / (MaxD * AbMMPerPx)), AxisY + 14,
    C_(224, 238, 228));
  Say(C, AxisX0 + Round(AxisW * LoMm / (MaxD * AbMMPerPx)) + 2, AxisY + 14,
    FScene.ProfileName(FScene.Profile), 7, CGreen);

  { end caps }
  Seg(C, AxisX0 + Round(AxisW * Rec.D10 / MaxD), AxisY - 10,
    AxisX0 + Round(AxisW * Rec.D10 / MaxD), AxisY + 10, CMuted, 2);
  Seg(C, AxisX0 + Round(AxisW * Rec.D90 / MaxD), AxisY - 10,
    AxisX0 + Round(AxisW * Rec.D90 / MaxD), AxisY + 10, CMuted, 2);
  Say(C, AxisX0 + Round(AxisW * Rec.D10 / MaxD) - 12, AxisY + 16, 'D10', 7, CMuted);
  Say(C, AxisX0 + Round(AxisW * Rec.D90 / MaxD) - 10, AxisY + 16, 'D90', 7, CMuted);

  { the median needle }
  X := AxisX0 + Round(AxisW * Rec.Median / MaxD);
  Seg(C, X, AxisY - 16, X, AxisY + 12, CRed, 3);
  Say(C, X + 4, AxisY - 30, 'D50 ' + FormatFloat('0.00', Rec.Median * AbMMPerPx),
    8, CRed, True);

  { ticks every 0.1 mm }
  T := 0;
  while T * 0.1 <= MaxD * AbMMPerPx do
    begin
      Seg(C, AxisX0 + Round(AxisW * (T * 0.1) / (MaxD * AbMMPerPx)), AxisY + 8,
        AxisX0 + Round(AxisW * (T * 0.1) / (MaxD * AbMMPerPx)), AxisY + 12,
        CRule);
      Inc(T, 2);
    end;

  Say(C, AxisX0, AxisY + 30, '砂面覆盖率 '
    + FormatFloat('0.0', Rec.Cover * 100) + '%：底子露得越多，磨削越软。',
    8, CMuted);
end;

{ ----------------------------------------------------------------- the card }

procedure TAbrasiveForm.DrawCard(const C: TCanvas; const W, H: Integer);
var
  Rec: TAbRec;
  Y, ChartX, ChartW, ChartH, K, Px, Py: Integer;
  MinV, MaxV: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  Rec := FScene.Rec;

  Say(C, 16, 10, '粒 度 卡', 9, CInk, True);
  Seg(C, 14, 28, W - 14, 28, CRule);

  Say(C, 16, 36, FormatFloat('0.00', Rec.Median * AbMMPerPx) + ' mm', 24,
    VerdictColor(Rec.VerdictIdx), True);
  SayNum(C, W - 16, 42, '中位径 D50', 9, CMuted);

  Y := 76;
  Say(C, 16, Y, 'D10', 8, CMuted);
  SayNum(C, W - 16, Y, FormatFloat('0.00', Rec.D10 * AbMMPerPx) + ' mm', 9, CInk);
  Y := Y + 18;
  Say(C, 16, Y, 'D90', 8, CMuted);
  SayNum(C, W - 16, Y, FormatFloat('0.00', Rec.D90 * AbMMPerPx) + ' mm', 9, CInk);
  Y := Y + 18;
  Say(C, 16, Y, '均值', 8, CMuted);
  SayNum(C, W - 16, Y, FormatFloat('0.00', Rec.Mean * AbMMPerPx) + ' mm', 9, CInk);
  Y := Y + 18;
  Say(C, 16, Y, '覆盖率', 8, CMuted);
  SayNum(C, W - 16, Y, FormatFloat('0.0', Rec.Cover * 100) + '%', 9, CInk);

  Y := Y + 24;
  Box(C, 14, Y, W - 14, Y + 34,
    Pick(Rec.VerdictIdx = 0, C_(236, 245, 238),
      Pick(Rec.VerdictIdx = 1, C_(250, 246, 232), C_(251, 235, 232))));
  Say(C, 24, Y + 8, Rec.Verdict, 12, VerdictColor(Rec.VerdictIdx), True);
  Y := Y + 44;

  Say(C, 16, Y, '粘 连 与 成 本', 9, CInk, True);
  Y := Y + 18;
  Say(C, 16, Y, Format('%d 处两粒粘连，占 %.1f%%', [Rec.BigCount,
    Rec.BadShare * 100]), 8, CInk);
  Y := Y + 16;
  Say(C, 16, Y, Format('按每千条多出 %.0f 条折算（%s）',
    [Rec.ExtraBelts, '18 元/条']), 8, CMuted);
  Y := Y + 26;

  ChartH := 50;
  if Y + ChartH + 34 > H then Exit;
  Say(C, 16, Y, '切 点 扫 一 遍（横轴灰度，纵轴中位径）', 8, CInk, True);
  ChartX := 16;
  ChartW := W - 32;
  Y := Y + 16;
  Box(C, ChartX, Y, ChartX + ChartW, Y + ChartH, C_(247, 247, 244));
  MinV := 1e9;
  MaxV := -1;
  for K := 0 to AbSweepN - 1 do
    begin
      if FScene.SweepD(K) < MinV then MinV := FScene.SweepD(K);
      if FScene.SweepD(K) > MaxV then MaxV := FScene.SweepD(K);
    end;
  if MaxV - MinV < 1.0 then MaxV := MinV + 1.0;
  C.Pen.Color := CBlue;
  C.Pen.Width := 2;
  for K := 0 to AbSweepN - 1 do
    begin
      Px := ChartX + 4 + Round((ChartW - 8) * K / (AbSweepN - 1));
      Py := Y + ChartH - 4 - Round((ChartH - 8) * (FScene.SweepD(K) - MinV)
        / (MaxV - MinV));
      if K = 0 then C.MoveTo(Px, Py) else C.LineTo(Px, Py);
    end;
  C.Pen.Width := 1;
  Say(C, ChartX + 4, Y + ChartH + 2, FormatFloat('0', FScene.SweepT(0)), 7, CMuted);
  SayNum(C, ChartX + ChartW, Y + ChartH + 2,
    FormatFloat('0', FScene.SweepT(AbSweepN - 1)), 7, CMuted);
  Say(C, 16, Y + ChartH + 16, '切点从 130 挪到 210 灰，中位径只动 '
    + FormatFloat('0.00', (MaxV - MinV) * AbMMPerPx) + ' mm —— 这个数是砂给的。',
    8, CMuted);
end;

procedure TAbrasiveForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TAbrasiveForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPatch(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TAbrasiveForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawCard(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure TAbrasiveForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FScene.SetProfile(ComboPick.ItemIndex);
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  UpdateStatus('换了用途带，同一把砂另一个结论');
end;

procedure TAbrasiveForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  Rec: TAbRec;
  FileName: string;
begin
  FileName := DemoOutFile('grit_size', '.csv');
  Rec := FScene.Rec;
  Lines := TStringList.Create;
  try
    Lines.Add('cut,blobs,twins,median_mm,d10_mm,d90_mm,mean_mm,coverage,'
      + 'bad_share,extra_belts,profile,verdict');
    Lines.Add(Format('%.1f,%d,%d,%.4f,%.4f,%.4f,%.4f,%.4f,%.4f,%.2f,%s,%s',
      [Rec.Cut, Rec.Blobs, Rec.BigCount, Rec.Median * AbMMPerPx,
       Rec.D10 * AbMMPerPx, Rec.D90 * AbMMPerPx, Rec.Mean * AbMMPerPx,
       Rec.Cover, Rec.BadShare, Rec.ExtraBelts,
       FScene.ProfileName(FScene.Profile), Rec.Verdict]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TAbrasiveForm.BtnAboutClick(Sender: TObject);
var
  Rec: TAbRec;
begin
  Rec := FScene.Rec;
  ShowMessage('演示 330 ／ 涂附磨具·粒度检测' + sLineBreak + sLineBreak
    + Format('这一张砂面 %d 颗，中位径 %.2f mm（%.1f px），D10 %.2f、D90 %.2f，'
      + '覆盖 %.1f%%。', [Rec.Blobs, Rec.Median * AbMMPerPx, Rec.Median,
      Rec.D10 * AbMMPerPx, Rec.D90 * AbMMPerPx, Rec.Cover * 100])
    + sLineBreak + sLineBreak
    + '为什么用等效直径：砂粒不是圆的，同一个面积换成圆，直径只有一个数，'
    + '拿它跟砂号带比，比拿长短轴省事也稳。'
    + sLineBreak + sLineBreak
    + Format('粘连的两颗面积翻倍、直径大出一截（这里判掉 %d 处），'
      + '它们照样计数——因为底子上真的有两颗——但不进粒度分布，'
      + '不然中位径会被拉粗。', [Rec.BigCount])
    + sLineBreak + sLineBreak
    + '切点是写死的 155，不是拟合出来的：砂面是镜面反光，Otsu 会滑到底子上去，'
    + '把所有亮点连成一片。所以右边把切点从 130 扫到 210，'
    + '让你看见中位径只动百分之几毫米——这个数来自砂，不来自我挑的阈值。');
end;

procedure TAbrasiveForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TAbrasiveForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the grit card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(420, PaintCheck.ClientHeight);
    DrawCard(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TAbrasiveForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TAbrasiveForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TAbrasiveForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TAbrasiveForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
