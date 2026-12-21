unit _319_GradationForm;

{

  Window for demo 319 - the gradation tray (LCL).

  Ported from S:\Industry_Demo\_319_Gradation_Tray\_319_GradationForm.pas.

  Three trays photographed on the same plate, the curve they add up to, and the
  sieve table that turns the curve into a verdict.  The tray card is pictures;
  the right card is the argument.

      header
      KPI strip (d50 / passing the fine mesh / verdicts / cost per twenty)
      +--------------------------+--------------------------------+
      | three trays, one plate   | gradation curve against the    |
      | verdict chip on each     | target band, then the sieve    |
      |                          | table                          |
      +--------------------------+--------------------------------+

  Port notes:
    * the tray pictures are 360x260 grey images the scene writes as bytes.  The
      Delphi window pours them into a pf24bit ScanLine typed with TRGBTriple;
      this LCL publishes no such type, so they go through a TLazIntfImage with
      four bytes per pixel in the order B,G,R,A - the same route demo 318 uses
      and the probe in Temp\probe318 pinned down;
    * the paint boxes carry BorderSpacing L2/T36/R2/B2, which is what Delphi's
      Margins do for an aligned control - all four sides, or the preview comes
      out two pixels too wide;
    * ComboPick starts on the middle tray (目标) and the index is set in
      FormShow behind FSilent (defect #19); the handler assigns FSel straight
      from ItemIndex, so the guard also keeps the first paint from stealing a
      tray before Layout has run.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _319_GradationScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  TTrayPx = packed record B, G, R, A: Byte; end;
  TTrayRow = array[0..GrW - 1] of TTrayPx;
  PTrayRow = ^TTrayRow;

  TGradationForm = class(TForm)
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
    CardTrays: TPanel;
    LblTraysTitle: TLabel;
    LblTraysTag: TLabel;
    PaintTrays: TPaintBox;
    CardCurve: TPanel;
    LblCurveTitle: TLabel;
    LblCurveTag: TLabel;
    PaintCurve: TPaintBox;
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
    procedure PaintTraysPaint(Sender: TObject);
    procedure PaintCurvePaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TGradationScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FSel: Integer;
    FTrayBmp: array[0..GrTrays - 1] of TBitmap;
    procedure BuildBitmaps;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawTrays(const C: TCanvas; const W, H: Integer);
    procedure DrawCurve(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer;
      const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  GradationForm319: TGradationForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_319_Gradation_Tray';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CBandFill: TColor;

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

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor);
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

{ One tray picture: the scene hands 360x260 grey bytes, the bitmap is built row
  by row through an intf image.  The bitmap is reused, so the size is set once. }
procedure FillTray(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PTrayRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> GrW) or (ABmp.Height <> GrH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(GrW, GrH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to GrH - 1 do
      begin
        Row := PTrayRow(Img.GetDataLineStart(YY));
        for XX := 0 to GrW - 1 do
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

procedure TGradationForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('319 gradation tray');
  FOutDir := DemoExeDir;

  CDesk := C_(238, 240, 235);
  CCard := C_(255, 255, 255);
  CRule := C_(206, 210, 202);
  CInk := C_(34, 38, 34);
  CMuted := C_(118, 124, 114);
  CRed := C_(176, 58, 52);
  CGreen := C_(46, 112, 74);
  CBlue := C_(48, 86, 140);
  CAmber := C_(196, 140, 44);
  CBandFill := C_(223, 236, 224);

  FScene := TGradationScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FSel := 1;
  FillChar(FTrayBmp, SizeOf(FTrayBmp), 0);
  BuildBitmaps;

  Color := CDesk;
  PanelTop.Color := CDesk;
  PanelKpi.Color := CDesk;
  PanelBody.Color := CDesk;
  PanelBottom.Color := CDesk;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardTrays.Color := CCard;
  CardCurve.Color := CCard;

  Caption := '319 筛分台 — 拍一张照片，出一条级配曲线';
  LblTitle.Caption := '筛 分 台';
  LblSub.Caption := '319 · 建材 · 二十车抽一车、两小时筛一次；这种检法，十九车是靠运气出厂的';
  BtnClose.Caption := '关闭';

  LblTraysTitle.Caption := '三 盘 料';
  LblTraysTag.Caption := '同一块底板、同样的光；粒子按面积换算粒径，面积占比当质量占比';
  LblCurveTitle.Caption := '级 配 曲 线';
  LblCurveTag.Caption := '绿带是目标级配 ±10 点；出去两次就不是客户买的那一档';

  LblPickCap.Caption := '看哪一盘';
  BtnExport.Caption := '导出曲线';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('偏细');
  ComboPick.Items.Add('目标');
  ComboPick.Items.Add('偏粗');
end;

procedure TGradationForm.FormDestroy(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to GrTrays - 1 do
    if FTrayBmp[I] <> nil then FTrayBmp[I].Free;
  FScene.Free;
end;

procedure TGradationForm.BuildBitmaps;
var
  I: Integer;
begin
  for I := 0 to GrTrays - 1 do
    begin
      if FTrayBmp[I] = nil then
        begin
          FTrayBmp[I] := TBitmap.Create;
          FTrayBmp[I].PixelFormat := pf32bit;
          FTrayBmp[I].SetSize(GrW, GrH);
        end;
      FillTray(FTrayBmp[I], FScene.ImagePtr(I));
    end;
end;

procedure TGradationForm.FormShow(Sender: TObject);
begin
  { The picker starts on the target tray, set here and not in FormCreate
    (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 1;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('三盘料都摊平了');
end;

procedure TGradationForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TGradationForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TGradationForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintTrays.Invalidate;
  PaintCurve.Invalidate;
  if FReady then UpdateStatus('窗口尺寸变了，料盘重排');
  FReady := True;
end;

procedure TGradationForm.Layout;
var
  W, W4: Integer;
begin
  W := PanelKpi.ClientWidth - 24;
  if W < 320 then W := 320;
  W4 := W div 4;
  Cell1.Width := W4;
  Cell2.Width := W4;
  Cell3.Width := W4;
  Cell4.Width := W4;

  { The trays keep 44 % of the width, but never squeeze the curve card below
    three hundred and eighty pixels. }
  W := PanelBody.ClientWidth;
  CardTrays.Width := W * 44 div 100;
  if CardTrays.Width < 420 then CardTrays.Width := 420;
  if CardTrays.Width > W - 380 then CardTrays.Width := W - 380;
end;

procedure TGradationForm.UpdateKpi;
var
  T0, T1, T2: TTray;
begin
  T0 := FScene.Tray(0);
  T1 := FScene.Tray(1);
  T2 := FScene.Tray(2);

  Cap1.Caption := '目标盘 d50';
  Val1.Caption := FormatFloat('0.0', T1.D50) + ' mm';
  Det1.Caption := Format('偏细 %s ／ 偏粗 %s，一盘差一整档',
    [FormatFloat('0.0', T0.D50), FormatFloat('0.0', T2.D50)]);

  Cap2.Caption := '过 5 mm';
  Val2.Caption := FormatFloat('0.0', T1.Pass[0]) + '%';
  Det2.Caption := Format('带内 %s～%s%%；偏细 %s%%，偏粗 %s%%',
    [FormatFloat('0', FScene.BandLo(0)), FormatFloat('0', FScene.BandHi(0)),
     FormatFloat('0.0', T0.Pass[0]), FormatFloat('0.0', T2.Pass[0])]);

  Cap3.Caption := '判读';
  Val3.Caption := IntToStr(T0.FailSieves) + ' / ' + IntToStr(T2.FailSieves);
  Det3.Caption := Format('偏细出界 %d 孔，偏粗出界 %d 孔，目标 0 孔',
    [T0.FailSieves, T2.FailSieves]);

  Cap4.Caption := '每 20 车';
  Val4.Caption := FormatFloat('#,##0', FScene.PhotoCostPerTwenty) + ' 元';
  Det4.Caption := Format('抽检要 %s 元：240 元筛费 ＋ 19 车靠运气',
    [FormatFloat('#,##0', FScene.SpotCostPerTwenty)]);
end;

procedure TGradationForm.UpdateStatus(const ANote: string);
var
  T: TTray;
begin
  T := FScene.Tray(FSel);
  LblStatus.Caption := Format('%s盘：%d 块料 · %d 个连通块 · d50 %.1f mm · '
    + '过 5mm %.1f%% · 出界 %d 孔 · 判读 %s ／ %s',
    [FScene.KindName(FSel), T.Stones, T.Pieces, T.D50, T.Pass[0],
     T.FailSieves, T.Verdict, ANote]);
end;

{ ------------------------------------------------------------ the tray card }

procedure TGradationForm.DrawTrays(const C: TCanvas; const W, H: Integer);
var
  I, Y, ImgH, ImgW, X, TxtX: Integer;
  T: TTray;
  Frame: TColor;
begin
  Box(C, 0, 0, W, H, CCard);

  ImgW := W - 28;
  ImgH := (ImgW * GrH) div GrW;
  if ImgH > 176 then
    begin
      ImgH := 176;
      ImgW := (ImgH * GrW) div GrH;
    end;

  Y := 6;
  for I := 0 to GrTrays - 1 do
    begin
      T := FScene.Tray(I);
      X := 14;
      C.StretchDraw(Rect(X, Y, X + ImgW, Y + ImgH), FTrayBmp[I]);

      Frame := CInk;
      if I = 0 then Frame := CRed;
      if I = 2 then Frame := CBlue;
      C.Brush.Style := bsClear;
      C.Pen.Color := Pick(I = FSel, CAmber, Frame);
      C.Pen.Width := Pick(I = FSel, 3, 1);
      C.Rectangle(X - 1, Y - 1, X + ImgW + 1, Y + ImgH + 1);
      C.Pen.Width := 1;

      TxtX := X + ImgW + 12;
      if TxtX + 110 < W then
        begin
          Say(C, TxtX, Y + 6, FScene.KindName(I), 11,
            Pick(I = 0, CRed, Pick(I = 2, CBlue, CGreen)), True);
          Say(C, TxtX, Y + 30, Format('%d 块', [T.Pieces]), 9, CMuted);
          Say(C, TxtX, Y + 50, Format('d50 %s mm',
            [FormatFloat('0.0', T.D50)]), 9, CInk);
          Say(C, TxtX, Y + 70, Format('过 5mm %s%%',
            [FormatFloat('0.0', T.Pass[0])]), 9, CInk);
          if T.FailSieves = 0 then
            Say(C, TxtX, Y + 94, '合格', 12, CGreen, True)
          else
            Say(C, TxtX, Y + 94, Format('%s · 出界 %d', [T.Verdict,
              T.FailSieves]), 11, CRed, True);
        end;

      Y := Y + ImgH + 14;
    end;

  if Y + 30 < H then
    begin
      Seg(C, 12, Y + 2, W - 12, Y + 2, CRule);
      Say(C, 14, Y + 8, '不黏连是这里的前提：石头互相不接触，所以一个连通块就是一块料。'
        + '真实现场黏连时，得先做链式腐蚀。', 8, CMuted);
    end;
end;

{ ----------------------------------------------------------- the curve card }

procedure TGradationForm.DrawCurve(const C: TCanvas; const W, H: Integer);
var
  PX, PY, PW, PH, I, S, X, Y, Y2, TableY, RowH: Integer;
  T: TTray;
  V, Lo, Hi: Double;
  Col: TColor;

  function XOf(const AMM: Double): Integer;
  begin
    Result := PX + Round(PW * (AMM - 3) / 24);
  end;

  function YOf(const APct: Double): Integer;
  begin
    Result := PY + PH - Round(PH * APct / 100);
  end;

  { One tray as one polyline, drawn through the sieve points plus the two open
    ends at 3 mm and 27 mm, so the curve meets the axes. }
  procedure PlotTray(const AIndex: Integer);
  var
    K: Integer;
  begin
    case AIndex of
      0: C.Pen.Color := CRed;
      1: C.Pen.Color := CGreen;
    else
      C.Pen.Color := CBlue;
    end;
    C.Pen.Width := Pick(AIndex = FSel, 2, 1);
    for K := 0 to GrSieves - 1 do
      begin
        X := XOf(FScene.SieveMM(K));
        Y := YOf(FScene.Tray(AIndex).Pass[K]);
        if K = 0 then
          begin
            C.MoveTo(XOf(3), YOf(0));
            C.LineTo(X, Y);
          end;
        C.LineTo(X, Y);
      end;
    C.LineTo(XOf(27), YOf(100));
    C.Pen.Width := 1;
  end;

begin
  Box(C, 0, 0, W, H, CCard);

  PX := 56;
  PY := 14;
  PW := W - 56 - 26;
  PH := H * 46 div 100 - 20;

  { the band: the target mix plus or minus ten points, stepped per sieve so
    it follows the curve instead of pretending to be straight }
  for S := 0 to GrSieves - 1 do
    begin
      Lo := FScene.SieveMM(S);
      if S < GrSieves - 1 then Hi := FScene.SieveMM(S + 1) - 0.01
      else Hi := Lo + 2;
      Box(C, XOf(Lo), YOf(FScene.BandHi(S)), XOf(Hi), YOf(FScene.BandLo(S)),
        CBandFill);
      if S < GrSieves - 1 then
        Box(C, XOf(Hi), YOf(FScene.BandHi(S + 1)), XOf(Hi) + 3,
          YOf(FScene.BandLo(S + 1)), CBandFill);
    end;

  for I := 0 to 4 do
    begin
      Y := PY + PH * I div 4;
      Seg(C, PX, Y, PX + PW, Y, CRule);
      SayNum(C, PX - 6, Y - 7, IntToStr(100 - 25 * I), 8, CMuted);
    end;

  for I := 0 to 4 do
    begin
      X := XOf(FScene.SieveMM(I));
      Seg(C, X, PY, X, PY + PH, C_(226, 230, 222));
      SayNum(C, X + 8, PY + PH + 4, FormatFloat('0', FScene.SieveMM(I)), 8,
        CMuted);
    end;

  PlotTray(0);
  PlotTray(2);
  PlotTray(1);

  Seg(C, PX, PY + PH, PX + PW, PY + PH, CInk);
  Say(C, PX, PY - 12, '通过率 %', 8, CMuted);
  Say(C, PX + PW - 20, PY + PH + 18, '筛孔 mm', 8, CMuted);

  { the table: five sieves, three trays, a tick or a cross }
  TableY := PY + PH + 34;
  RowH := (H - TableY - 14) div (GrSieves + 1);
  if RowH > 26 then RowH := 26;

  Say(C, 14, TableY, '筛孔', 8, CMuted);
  SayNum(C, 150, TableY, '目标', 8, CMuted);
  SayNum(C, 232, TableY, '偏细', 8, CMuted);
  SayNum(C, 314, TableY, '偏粗', 8, CMuted);
  Say(C, 330, TableY, '带内', 8, CMuted);
  Seg(C, 12, TableY + RowH - 6, W - 12, TableY + RowH - 6, CInk);

  for S := 0 to GrSieves - 1 do
    begin
      Y := TableY + RowH * (S + 1);
      SayNum(C, 44, Y, FormatFloat('0', FScene.SieveMM(S)), 9, CInk);
      SayNum(C, 150, Y, FormatFloat('0.0', FScene.Tray(1).Pass[S]), 9, CInk);
      SayNum(C, 232, Y, FormatFloat('0.0', FScene.Tray(0).Pass[S]), 9,
        Pick((FScene.Tray(0).Pass[S] < FScene.BandLo(S))
        or (FScene.Tray(0).Pass[S] > FScene.BandHi(S)), CRed, CMuted));
      SayNum(C, 314, Y, FormatFloat('0.0', FScene.Tray(2).Pass[S]), 9,
        Pick((FScene.Tray(2).Pass[S] < FScene.BandLo(S))
        or (FScene.Tray(2).Pass[S] > FScene.BandHi(S)), CBlue, CMuted));

      V := FScene.Tray(1).Pass[S];
      if (V < FScene.BandLo(S)) or (V > FScene.BandHi(S)) then
        Say(C, 336, Y, '×', 10, CRed)
      else
        Say(C, 336, Y, '√', 10, CGreen);

      Say(C, 360, Y, Format('%s～%s%%',
        [FormatFloat('0', FScene.BandLo(S)), FormatFloat('0', FScene.BandHi(S))]),
        8, CMuted);

      Seg(C, 12, Y + RowH - 6, W - 12, Y + RowH - 6, C_(238, 240, 234));
    end;

  if TableY + RowH * 6 + 24 < H then
    begin
      T := FScene.Tray(1);
      Col := CGreen;
      Say(C, 14, TableY + RowH * 6 + 4, Format('目标盘 %d 块料过五孔全在带内；'
        + '偏细在 5 mm 就超上限，偏粗在 10 mm 还不够下限。', [T.Pieces]), 9, Col);
      Say(C, 14, TableY + RowH * 6 + 22,
        '两秒出一盘，二十车成本 ' + FormatFloat('#,##0',
        FScene.PhotoCostPerTwenty) + ' 元；筛一次的 240 元能拍八十盘。', 8, CMuted);
    end;
end;

procedure TGradationForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TGradationForm.PaintTraysPaint(Sender: TObject);
begin
  try
    DrawTrays(PaintTrays.Canvas, PaintTrays.ClientWidth, PaintTrays.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintTrays.Canvas, PaintTrays.ClientWidth,
        PaintTrays.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TGradationForm.PaintCurvePaint(Sender: TObject);
begin
  try
    DrawCurve(PaintCurve.Canvas, PaintCurve.ClientWidth, PaintCurve.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCurve.Canvas, PaintCurve.ClientWidth,
        PaintCurve.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure TGradationForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FSel := ComboPick.ItemIndex;
  if FSel < 0 then FSel := 1;
  PaintTrays.Invalidate;
  PaintCurve.Invalidate;
  UpdateStatus('换了一盘');
end;

procedure TGradationForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I, S: Integer;
  FileName: string;
begin
  FileName := DemoOutFile('gradation_curves', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('tray,sieve_mm,target_pct,band_lo,band_hi,tray_pct,verdict');
    for I := 0 to GrTrays - 1 do
      for S := 0 to GrSieves - 1 do
        Lines.Add(Format('%s,%.0f,%.2f,%.2f,%.2f,%.2f,%s',
          [FScene.KindName(I), FScene.SieveMM(S),
           FScene.Tray(1).Pass[S], FScene.BandLo(S), FScene.BandHi(S),
           FScene.Tray(I).Pass[S], FScene.Tray(I).Verdict]));
    for I := 0 to GrTrays - 1 do
      Lines.Add(Format('# %s stones=%d pieces=%d d50=%.2f',
        [FScene.KindName(I), FScene.Tray(I).Stones, FScene.Tray(I).Pieces,
         FScene.Tray(I).D50]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TGradationForm.BtnAboutClick(Sender: TObject);
var
  T0, T1, T2: TTray;
begin
  T0 := FScene.Tray(0);
  T1 := FScene.Tray(1);
  T2 := FScene.Tray(2);
  ShowMessage('演示 319 ／ 建材·骨料级配' + sLineBreak + sLineBreak
    + Format('三盘料：偏细 %d 块、目标 %d 块、偏粗 %d 块；'
      + '粒径中位 %s / %s / %s mm。',
      [T0.Pieces, T1.Pieces, T2.Pieces, FormatFloat('0.0', T0.D50),
       FormatFloat('0.0', T1.D50), FormatFloat('0.0', T2.D50)])
    + sLineBreak + sLineBreak
    + '石料用固定种子逐块生成，粒子用阈值＋八连通标记，'
    + '按面积换等效粒径，面积占比当质量占比，落进六个粒径箱，'
    + '六个箱子给出五孔通过率。' + sLineBreak + sLineBreak
    + Format('判据不是编的：以目标盘为基准 ±10 点。偏细出界 %d 孔、'
      + '偏粗出界 %d 孔、目标 0 孔。', [T0.FailSieves, T2.FailSieves])
    + sLineBreak + sLineBreak
    + Format('钱：二十车抽一车筛，240 元筛费，其余十九车按四分之一不合格算返工，'
      + '合计 %s 元；全拍照 %s 元。',
      [FormatFloat('#,##0', FScene.SpotCostPerTwenty),
       FormatFloat('#,##0', FScene.PhotoCostPerTwenty)])
    + sLineBreak + sLineBreak
    + '自检逐条验过：三盘块数、d50 排序、通过率随筛孔单调、'
    + '偏细比目标多过 5mm、偏粗比目标少过 10mm、六箱合计 100%、'
    + '三盘判读与出界孔数、连通块数与摆入块数一致（说明没有黏连合并）。');
end;

procedure TGradationForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TGradationForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the curve card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel (758x640 at the default window). }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintCurve.ClientWidth);
    Bmp.Height := Math.Max(280, PaintCurve.ClientHeight);
    DrawCurve(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TGradationForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TGradationForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TGradationForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TGradationForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintTrays.Invalidate;
  PaintCurve.Invalidate;
  PaintTrays.Update;
  PaintCurve.Update;
end;

end.
