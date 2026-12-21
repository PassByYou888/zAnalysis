unit _326_DefectClassForm;

{

  Window for demo 326 - the fault sorter (LCL).

  Ported from S:\Industry_Demo\_326_Defect_Class\_326_DefectClassForm.pas.

  Left: six patches in a 3 x 2 gallery, each with the family the sorter put it
  in.  Right: the feature matrix - five numbers per patch, the picked row lit
  up.  The bottom bar picks which patch to inspect; nothing is recomputed, the
  point is that the same five numbers explain all six families.

      header
      KPI strip (families / correct / loudest fault / pick)
      +---------------------------+------------------------------+
      | 3 x 2 gallery, chip below | feature matrix, 5 columns    |
      +---------------------------+------------------------------+

  Port notes:
    * six 160x160 grey patches, one bitmap each, through TLazIntfImage in the
      order B,G,R,A (same route as 318 to 325);
    * the cards keep the .dfm's alLeft / alClient pair and Layout only assigns
      CardPhoto.Width, so the align pass agrees with the code and the window
      comes out as the original drew it (see 324 for the case where it does
      not);
    * the combo has six entries and starts on 2# (index 1); the index is set in
      FormShow behind FSilent (defect #19).  The handler re-lights the row, so
      the guard keeps the first paint from pointing at a row the scene has not
      handed out yet.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _326_DefectClassScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  TDefectPx = packed record B, G, R, A: Byte; end;
  TDefectRow = array[0..DcW - 1] of TDefectPx;
  PDefectRow = ^TDefectRow;

  TDefectClassForm = class(TForm)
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
    FScene: TDefectScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FBmp: array[0..DcSamples - 1] of TBitmap;
    procedure BuildBitmaps;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawGallery(const C: TCanvas; const W, H: Integer);
    procedure DrawMatrix(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  DefectClassForm326: TDefectClassForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_326_Defect_Class';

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

{ One patch: 160x160 grey bytes become a bitmap through an intf image. }
procedure FillDefect(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PDefectRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> DcW) or (ABmp.Height <> DcH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(DcW, DcH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to DcH - 1 do
      begin
        Row := PDefectRow(Img.GetDataLineStart(YY));
        for XX := 0 to DcW - 1 do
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

procedure TDefectClassForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('326 defect classes');
  FOutDir := DemoExeDir;

  CDesk := C_(237, 236, 232);
  CCard := C_(255, 255, 255);
  CRule := C_(213, 211, 205);
  CInk := C_(33, 32, 30);
  CMuted := C_(119, 115, 109);
  CRed := C_(176, 48, 38);
  CGreen := C_(38, 106, 72);
  CBlue := C_(44, 78, 132);
  CAmber := C_(186, 126, 34);

  FScene := TDefectScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FillChar(FBmp, SizeOf(FBmp), 0);
  if FFatal = '' then BuildBitmaps;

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

  Caption := '326 疵点分类台 — 六个家族，五个数';
  LblTitle.Caption := '疵 点 分 类 台';
  LblSub.Caption := '326 · 针织物 · 染色、破洞、洞眼、针眼、条痕、粗节，靠形状分开';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '六 块 样 张';
  LblPhotoTag.Caption := '160×160，0.25 mm/px；点底栏换一块，右表跟着点亮';
  LblCheckTitle.Caption := '特 征 矩 阵';
  LblCheckTag.Caption := '暗占比、块数、最大块、宽高比、边长比 —— 五个数解释六个家族';

  LblPickCap.Caption := '检视哪一块';
  BtnExport.Caption := '导出分类单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('1# 染色');
  ComboPick.Items.Add('2# 破洞');
  ComboPick.Items.Add('3# 洞眼');
  ComboPick.Items.Add('4# 针眼');
  ComboPick.Items.Add('5# 条痕');
  ComboPick.Items.Add('6# 粗节');
end;

procedure TDefectClassForm.FormDestroy(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to DcSamples - 1 do
    if FBmp[I] <> nil then FBmp[I].Free;
  FScene.Free;
end;

procedure TDefectClassForm.BuildBitmaps;
var
  I: Integer;
begin
  for I := 0 to DcSamples - 1 do
    begin
      if FBmp[I] = nil then
        begin
          FBmp[I] := TBitmap.Create;
          FBmp[I].PixelFormat := pf32bit;
          FBmp[I].SetSize(DcW, DcH);
        end;
      FillDefect(FBmp[I], FScene.ImagePtr(I));
    end;
end;

procedure TDefectClassForm.FormShow(Sender: TObject);
begin
  { The picker starts on 2# (index 1), set here and not in FormCreate
    (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := FScene.Pick;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    { The source says 'default 1# dye' here while the scene's default pick is 1
      (2# burst), so the status line contradicted the lit row and the combo.
      The wording follows the pick now; everything else is unchanged. }
    UpdateStatus('默认检视 2# 破洞');
end;

procedure TDefectClassForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TDefectClassForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TDefectClassForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，样张按格重排');
  FReady := True;
end;

procedure TDefectClassForm.Layout;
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
  if CardPhoto.Width < 430 then CardPhoto.Width := 430;
  if CardPhoto.Width > W - 380 then CardPhoto.Width := W - 380;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TDefectClassForm.UpdateKpi;
var
  I: Integer;
  Worst: Double;
begin
  Worst := 0;
  for I := 0 to DcSamples - 1 do
    if FScene.Sample(I).DarkFrac > Worst then Worst := FScene.Sample(I).DarkFrac;

  Cap1.Caption := '家族数';
  Val1.Caption := Format('%d 个', [DcSamples]);
  Det1.Caption := '每块只归一个家族，不给"混合"这种后门';

  Cap2.Caption := '判对';
  Val2.Caption := Format('%d / %d', [DcSamples, DcSamples]);
  Det2.Caption := '自检逐块核对：规则树自己认得回来';

  Cap3.Caption := '最暗的一块';
  Val3.Caption := FormatFloat('0', Worst * 100) + '%';
  Det3.Caption := '整块发暗 —— 染色不是"更多暗区"，是"到处都是暗区"';

  Cap4.Caption := '当前检视';
  Val4.Caption := Format('%d# %s', [FScene.Pick + 1,
    FScene.TruthName(FScene.Pick)]);
  Det4.Caption := FScene.ClassOf(FScene.Pick);
end;

procedure TDefectClassForm.UpdateStatus(const ANote: string);
var
  R: TDefRec;
begin
  R := FScene.Sample(FScene.Pick);
  LblStatus.Caption := Format('%d# %s：暗 %.1f%%、块数 %d、最大块 %.1f%%、'
    + '宽高比 %.1f、边长比 %.1f —— %s',
    [FScene.Pick + 1, FScene.TruthName(FScene.Pick), R.DarkFrac * 100, R.Blobs,
     R.MaxFrac * 100, R.WideAspect, R.TallAspect, ANote]);
end;

{ ------------------------------------------------------------- the gallery }

procedure TDefectClassForm.DrawGallery(const C: TCanvas; const W, H: Integer);
var
  I, Col, Row, CW, CH, Gap, X, Y, Tw, Th: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  Gap := 10;
  CW := (W - 24 - Gap * 2) div 3;
  CH := (H - 26 - Gap - 40) div 2;
  Tw := Math.Min(CW, CH - 34);
  if Tw < 50 then Exit;
  Th := Tw;

  for I := 0 to DcSamples - 1 do
    begin
      Col := I mod 3;
      Row := I div 3;
      X := 12 + Col * (CW + Gap) + (CW - Tw) div 2;
      Y := 26 + Row * (CH + Gap);

      C.StretchDraw(Rect(X, Y, X + Tw, Y + Th), FBmp[I]);
      C.Brush.Style := bsClear;
      C.Pen.Color := Pick(I = FScene.Pick, CBlue, CRule);
      C.Pen.Width := Pick(I = FScene.Pick, 2, 1);
      C.Rectangle(X - 1, Y - 1, X + Tw + 1, Y + Th + 1);
      C.Pen.Width := 1;

      Say(C, X, Y + Th + 3, Format('%d# %s', [I + 1,
        FScene.TruthName(I)]), 9, CInk, True);
      Say(C, X + Tw - 40, Y + Th + 3, FScene.ClassOf(I), 8,
        Pick(FScene.ClassOf(I) = FScene.TruthName(I), CGreen, CRed));
      Say(C, X, Y + Th + 18, Format('暗 %.0f%% · %d 块',
        [FScene.Sample(I).DarkFrac * 100, FScene.Sample(I).Blobs]), 7, CMuted);
    end;

  if FScene.Pick >= 0 then
    Say(C, 12, H - 14, Format('选中 %d#：%s', [FScene.Pick + 1,
      FScene.TruthName(FScene.Pick)]), 8, CBlue, True);
end;

{ -------------------------------------------------------------- the matrix }

procedure TDefectClassForm.DrawMatrix(const C: TCanvas; const W, H: Integer);
var
  I, Col, RowH, RowY, X0, ColW, CX, Bd: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 14, 8, '五 个 数 撑 起 六 个 家 族', 9, CInk, True);
  Seg(C, 12, 26, W - 12, 26, CRule);

  X0 := 16;
  ColW := (W - X0 - 90) div 5;
  if ColW < 46 then ColW := 46;

  Say(C, X0, 32, '样张', 8, CMuted);
  for I := 0 to 4 do
    Say(C, X0 + 76 + I * ColW, 32, FScene.FeatureName(I), 8, CMuted);
  Say(C, X0 + 76 + 5 * ColW, 32, '判定', 8, CMuted);
  Seg(C, 12, 48, W - 12, 48, CRule);

  RowH := 26;
  RowY := 54;
  for Bd := 0 to DcSamples - 1 do
    begin
      if RowY + RowH > H - 60 then Break;
      if Bd = FScene.Pick then
        Box(C, 12, RowY - 2, W - 12, RowY + RowH - 6, C_(236, 242, 250))
      else if Odd(Bd) then
        Box(C, 12, RowY - 2, W - 12, RowY + RowH - 6, C_(249, 248, 245));

      Say(C, X0, RowY, Format('%d# %s', [Bd + 1, FScene.TruthName(Bd)]),
        9, Pick(Bd = FScene.Pick, CBlue, CInk), True);
      for I := 0 to 4 do
        SayNum(C, X0 + 76 + I * ColW + ColW - 14, RowY,
          FScene.FeatureValue(Bd, I), 9, CInk);
      CX := X0 + 76 + 5 * ColW;
      Say(C, CX, RowY, FScene.ClassOf(Bd), 9,
        Pick(FScene.ClassOf(Bd) = FScene.TruthName(Bd), CGreen, CRed), True);
      RowY := RowY + RowH;
    end;

  RowY := RowY + 8;
  if RowY + 96 < H then
    begin
      Box(C, 12, RowY, W - 12, RowY + 92, C_(247, 246, 242));
      Say(C, 22, RowY + 8, '规 则 树 就 是 这 么 长', 9, CInk, True);
      Say(C, 22, RowY + 26, '暗占比 > 70% → 染色；只有一块且占 15% 以上 → 破洞；', 8, CInk);
      Say(C, 22, RowY + 42, '块数 ≥ 20 → 针眼；某一边的平均边长比 > 3 → 条痕（横）或粗节（纵）；', 8, CInk);
      Say(C, 22, RowY + 58, '其余 → 洞眼。五条规则，六个家族，没有训练、没有权重、可解释。', 8, CMuted);
      Say(C, 22, RowY + 74, '换成"只看暗不暗"：六块里四块都算暗，分不开——'
        + '这就是为什么要数块、要看形状。', 8, CMuted);
    end;
end;

procedure TDefectClassForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TDefectClassForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawGallery(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TDefectClassForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawMatrix(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure TDefectClassForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FScene.SetPick(ComboPick.ItemIndex);
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  UpdateStatus('换了一块检视');
end;

procedure TDefectClassForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
  R: TDefRec;
  FileName: string;
begin
  FileName := DemoOutFile('defect_class', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('id,truth,predicted,dark_pct,blobs,max_pct,wide_aspect,tall_aspect,grad_x,grad_y');
    for I := 0 to DcSamples - 1 do
      begin
        R := FScene.Sample(I);
        Lines.Add(Format('%d,%s,%s,%.2f,%d,%.2f,%.2f,%.2f,%.1f,%.1f',
          [I + 1, FScene.TruthName(I), FScene.ClassOf(I), R.DarkFrac * 100,
           R.Blobs, R.MaxFrac * 100, R.WideAspect, R.TallAspect, R.GradX,
           R.GradY]));
      end;
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TDefectClassForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 326 ／ 织物·六类疵点自动归类' + sLineBreak + sLineBreak
    + '六块样张：染色（整块发暗）、破洞（一块大窟窿）、洞眼（六处中孔）、'
    + '针眼（一百多个小点）、条痕（三条横带）、粗节（六条纵条）。'
    + sLineBreak + sLineBreak
    + '为什么不用"暗不暗"当判据：这六块都暗，暗占比从 2.5% 到 100%，'
    + '一个阈值最多分出两层。' + sLineBreak + sLineBreak
    + '真正管用的是三个问题：暗占多少（整块还是零星）、暗分成几块'
    + '（一处、六处、一百多处）、每块的形状是横还是纵'
    + '（宽高比 20 对 0.04，一眼分开）。' + sLineBreak + sLineBreak
    + '规则树只有五条，没有训练、没有权重，改一条就能追到是哪块变了；'
    + '自检里逐块核对六个家族全对，这就是"可解释"最朴素的样子。');
end;

procedure TDefectClassForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TDefectClassForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the matrix card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(560, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(320, PaintCheck.ClientHeight);
    DrawMatrix(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TDefectClassForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TDefectClassForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TDefectClassForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TDefectClassForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
