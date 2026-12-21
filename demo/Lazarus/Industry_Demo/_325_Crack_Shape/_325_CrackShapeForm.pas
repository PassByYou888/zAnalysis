unit _325_CrackShapeForm;

{

  Window for demo 325 - the crack shape bench (LCL).

  Ported from S:\Industry_Demo\_325_Crack_Shape\_325_CrackShapeForm.pas.

  Two patches side by side on the left, each with its continuity bar under it;
  the right card is one comparison table with a verdict chip per row.  The
  limit in the bottom bar changes nothing about the pixels - only the chips,
  which is exactly the point: the same crack is a problem or not depending on
  which side of the wall it is on.

      header
      KPI strip (width column / width slab / worst share / verdict)
      +--------------------------------+---------------------------+
      | two 320x320 patches, side by   | comparison table, one chip |
      | side, continuity bar under each| per row                    |
      +--------------------------------+---------------------------+

  Port notes:
    * the two patches are 320x320 grey bytes each.  The Delphi window writes
      them into a pf24bit ScanLine with TRGBTriple, which LCL does not publish,
      so they go through a TLazIntfImage in the order B,G,R,A (same route as
      318 to 324);
    * the cards keep the .dfm's alLeft / alClient pair: this layout is the one
      pair in the batch that the align pass agrees with, so nothing has to be
      parked on alNone here - 324 is the exception, not the rule;
    * the combo starts on the 0.60 mm limit (index 1) and the index is set in
      FormShow behind FSilent (defect #19).  The handler only re-judges, but
      the guard keeps the first paint from reading a limit the scene has not
      settled on yet.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _325_CrackShapeScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  TCrackPx325 = packed record B, G, R, A: Byte; end;
  TCrackRow325 = array[0..CsW - 1] of TCrackPx325;
  PCrackRow325 = ^TCrackRow325;

  TCrackShapeForm = class(TForm)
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
    FScene: TCrackShapeScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FBmp: array[0..CsSamples - 1] of TBitmap;
    procedure BuildBitmaps;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPatches(const C: TCanvas; const W, H: Integer);
    procedure DrawCompare(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  CrackShapeForm325: TCrackShapeForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_325_Crack_Shape';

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

function VerdictColor(const AIndex: Integer): TColor;
begin
  case AIndex of
    0: Result := CGreen;
    1: Result := CAmber;
  else
    Result := CRed;
  end;
end;

{ One patch: 320x320 grey bytes become a bitmap through an intf image. }
procedure FillPatch(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PCrackRow325;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> CsW) or (ABmp.Height <> CsH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(CsW, CsH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to CsH - 1 do
      begin
        Row := PCrackRow325(Img.GetDataLineStart(YY));
        for XX := 0 to CsW - 1 do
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

procedure TCrackShapeForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('325 crack shape');
  FOutDir := DemoExeDir;

  CDesk := C_(236, 235, 231);
  CCard := C_(255, 255, 255);
  CRule := C_(212, 210, 204);
  CInk := C_(34, 33, 31);
  CMuted := C_(118, 114, 108);
  CRed := C_(178, 52, 40);
  CGreen := C_(38, 106, 72);
  CBlue := C_(42, 78, 134);
  CAmber := C_(186, 126, 34);

  FScene := TCrackShapeScene.Create;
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

  Caption := '325 缝形台 — 宽不宽是一件事，连不连是另一件';
  LblTitle.Caption := '缝 形 台';
  LblSub.Caption := '325 · 混凝土 · 一条贯穿到底的竖缝，一条断成四截的横缝';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '两 块 墙 皮';
  LblPhotoTag.Caption := '320×320，0.04 mm/px；下面那条细尺就是"最长的一段占几分"';
  LblCheckTitle.Caption := '对 照 判 定';
  LblCheckTag.Caption := '走向、段数、最长段占比、平均缝宽，一行一块';

  LblPickCap.Caption := '限宽口径';
  BtnExport.Caption := '导出缝形单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('0.30 mm');
  ComboPick.Items.Add('0.60 mm');
  ComboPick.Items.Add('0.90 mm');
end;

procedure TCrackShapeForm.FormDestroy(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to CsSamples - 1 do
    if FBmp[I] <> nil then FBmp[I].Free;
  FScene.Free;
end;

procedure TCrackShapeForm.BuildBitmaps;
var
  I: Integer;
begin
  for I := 0 to CsSamples - 1 do
    begin
      if FBmp[I] = nil then
        begin
          FBmp[I] := TBitmap.Create;
          FBmp[I].PixelFormat := pf32bit;
          FBmp[I].SetSize(CsW, CsH);
        end;
      FillPatch(FBmp[I], FScene.ImagePtr(I));
    end;
end;

procedure TCrackShapeForm.FormShow(Sender: TObject);
begin
  { The picker starts on the 0.60 mm limit, set here and not in FormCreate
    (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := FScene.Limit;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('按 0.60 mm 口径先看一眼');
end;

procedure TCrackShapeForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TCrackShapeForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TCrackShapeForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，两块墙皮重新对齐');
  FReady := True;
end;

procedure TCrackShapeForm.Layout;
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
  CardPhoto.Width := W * 55 div 100;
  if CardPhoto.Width < 460 then CardPhoto.Width := 460;
  if CardPhoto.Width > W - 400 then CardPhoto.Width := W - 400;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TCrackShapeForm.UpdateKpi;
var
  A, B: TCrackRec;
begin
  A := FScene.Sample(0);
  B := FScene.Sample(1);

  Cap1.Caption := '柱面竖缝';
  Val1.Caption := FormatFloat('0.00', A.WidthMM) + ' mm';
  Det1.Caption := Format('%s，%d 段', [FScene.Direction(0), A.Comps]);

  Cap2.Caption := '板面横缝';
  Val2.Caption := FormatFloat('0.00', B.WidthMM) + ' mm';
  Det2.Caption := Format('%s，%d 段，长度 %.0f mm',
    [FScene.Direction(1), B.Comps, B.MaxCompW * CsMMPerPx]);

  Cap3.Caption := '最长段占比';
  Val3.Caption := FormatFloat('0.0', A.Frac * 100) + '%';
  Det3.Caption := Format('对 %.0f%% —— 一边是整条，一边是碎块',
    [B.Frac * 100]);

  Cap4.Caption := '当前判定';
  Val4.Caption := FScene.Verdict(0);
  Det4.Caption := Format('按 %s；横缝 %s',
    [FScene.LimitText(FScene.Limit), FScene.Verdict(1)]);
end;

procedure TCrackShapeForm.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('%s：柱面 %s（%.2f mm）／板面 %s（%.2f mm）—— %s',
    [FScene.LimitText(FScene.Limit), FScene.Verdict(0), FScene.Sample(0).WidthMM,
     FScene.Verdict(1), FScene.Sample(1).WidthMM, ANote]);
end;

{ ------------------------------------------------------------- the patches }

procedure TCrackShapeForm.DrawPatches(const C: TCanvas; const W, H: Integer);
var
  I, SW, SH, X0, Y0, Gap, X, BarW, Filled: Integer;
  R: TCrackRec;
begin
  Box(C, 0, 0, W, H, CCard);
  Gap := 10;
  SW := (W - 24 - Gap) div 2;
  SH := SW * CsH div CsW;
  if SH > H - 78 then
    begin
      SH := H - 78;
      SW := SH * CsW div CsH;
    end;
  if SW < 50 then Exit;

  Y0 := 24;
  for I := 0 to CsSamples - 1 do
    begin
      X := 12 + I * (SW + Gap);
      C.StretchDraw(Rect(X, Y0, X + SW, Y0 + SH), FBmp[I]);
      C.Brush.Style := bsClear;
      C.Pen.Color := CRule;
      C.Rectangle(X - 1, Y0 - 1, X + SW + 1, Y0 + SH + 1);

      R := FScene.Sample(I);
      Say(C, X, Y0 - 18, Format('%s · %s', [FScene.Name(I),
        FScene.Direction(I)]), 9, CInk, True);
      Say(C, X + SW - 74, Y0 - 18, FScene.Verdict(I), 9, VerdictColor(
        FScene.VerdictIdx(I)), True);

      { the continuity bar: how much of this crack is one piece }
      BarW := SW;
      Box(C, X, Y0 + SH + 8, X + BarW, Y0 + SH + 16, C_(232, 230, 226));
      Filled := Round(BarW * R.Frac);
      if Filled < 2 then Filled := 2;
      Box(C, X, Y0 + SH + 8, X + Filled, Y0 + SH + 16,
        Pick(R.Frac >= 0.95, CRed, CBlue));
      Say(C, X, Y0 + SH + 20, Format('最长段 %.0f%% ／ %d 段 ／ %.2f mm',
        [R.Frac * 100, R.Comps, R.WidthMM]), 8, CMuted);
    end;
end;

{ ------------------------------------------------------------- the compare }

procedure TCrackShapeForm.DrawCompare(const C: TCanvas; const W, H: Integer);
var
  I, RowH, RowY, Col1, Col2, Col3, Col4, ColX: Integer;
  R: TCrackRec;
begin
  Box(C, 0, 0, W, H, CCard);

  Say(C, 14, 10, '一 行 一 块', 9, CInk, True);
  Seg(C, 12, 30, W - 12, 30, CRule);

  Col1 := 16;
  Col2 := W * 30 div 100;
  Col3 := W * 46 div 100;
  Col4 := W * 60 div 100;
  ColX := W - 16;

  Say(C, Col1, 38, '部位', 8, CMuted);
  Say(C, Col2, 38, '走向', 8, CMuted);
  SayNum(C, Col3 + 24, 38, '段数', 8, CMuted);
  SayNum(C, Col4 + 40, 38, '最长段', 8, CMuted);
  SayNum(C, ColX, 38, '平均宽', 8, CMuted);
  Seg(C, 12, 56, W - 12, 56, CRule);

  RowH := 34;
  RowY := 66;
  for I := 0 to CsSamples - 1 do
    begin
      R := FScene.Sample(I);
      Box(C, 12, RowY - 4, W - 12, RowY + RowH - 8,
        Pick(Odd(I), C_(249, 248, 245), CCard));
      Box(C, 12, RowY - 4, 16, RowY + RowH - 8, VerdictColor(FScene.VerdictIdx(I)));

      Say(C, Col1, RowY + 2, FScene.Name(I), 9, CInk, True);
      Say(C, Col1, RowY + 18, Format('%d × %d px 包络',
        [R.MaxCompW, R.MaxCompH]), 8, CMuted);

      Say(C, Col2, RowY + 2, FScene.Pattern(I), 9, CInk);
      SayNum(C, Col3 + 24, RowY + 2, IntToStr(R.Comps), 11, CInk, True);
      SayNum(C, Col4 + 40, RowY + 2, FormatFloat('0', R.Frac * 100) + '%',
        11, Pick(R.Frac >= 0.95, CRed, CBlue), True);
      SayNum(C, ColX, RowY + 2, FormatFloat('0.00', R.WidthMM), 11, CInk, True);

      Say(C, Col2, RowY + 20, FScene.Direction(I), 8, CMuted);
      SayNum(C, ColX, RowY + 20, FScene.Verdict(I), 8,
        VerdictColor(FScene.VerdictIdx(I)), True);
      RowY := RowY + RowH;
    end;

  { what the two numbers mean, side by side }
  RowY := RowY + 12;
  if RowY + 96 < H then
    begin
      Box(C, 12, RowY, W - 12, RowY + 88, C_(247, 246, 242));
      Say(C, 22, RowY + 8, '为 什 么 宽 度 不 是 全 部', 9, CInk, True);
      Say(C, 22, RowY + 26, '竖缝 0.80 mm 贯到底：段的占比 100%，荷载有路可走，'
        + '裂缝只会继续张，', 8, CInk);
      Say(C, 22, RowY + 42, '这是受力缝 —— 该加固的是构件，不是把缝抹上。', 8, CInk);
      Say(C, 22, RowY + 60, '横缝 0.20 mm 断四截：每段独立、方向一致，'
        + '多是板面干缩 —— 抹面加观察就够。', 8, CMuted);
    end;

  Say(C, 12, H - 14, Format('判定口径：宽 > %s 且为连续缝 → 需加固；'
    + '两者只中一条 → 观察·加密监测。', [FScene.LimitText(FScene.Limit)]),
    7, CMuted);
end;

procedure TCrackShapeForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TCrackShapeForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPatches(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TCrackShapeForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawCompare(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure TCrackShapeForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FScene.SetLimit(ComboPick.ItemIndex);
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  UpdateStatus('换了限宽口径，像素没动，判定动了');
end;

procedure TCrackShapeForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
  R: TCrackRec;
  FileName: string;
begin
  FileName := DemoOutFile('crack_shape', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('part,direction,pattern,comps,frac,max_w,max_h,width_px,width_mm,verdict');
    for I := 0 to CsSamples - 1 do
      begin
        R := FScene.Sample(I);
        Lines.Add(Format('%s,%s,%s,%d,%.3f,%d,%d,%.2f,%.2f,%s',
          [FScene.Name(I), FScene.Direction(I), FScene.Pattern(I), R.Comps,
           R.Frac, R.MaxCompW, R.MaxCompH, R.Width, R.WidthMM,
           FScene.Verdict(I)]));
      end;
    Lines.Add(Format('# limit=%s', [FScene.LimitText(FScene.Limit)]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TCrackShapeForm.BtnAboutClick(Sender: TObject);
var
  A, B: TCrackRec;
begin
  A := FScene.Sample(0);
  B := FScene.Sample(1);
  ShowMessage('演示 325 ／ 混凝土·裂缝形态与判定' + sLineBreak + sLineBreak
    + Format('柱面：宽 %.2f mm、%d 段、最长段占 %.0f%%，%s。',
      [A.WidthMM, A.Comps, A.Frac * 100, FScene.Verdict(0)])
    + sLineBreak
    + Format('板面：宽 %.2f mm、%d 段、最长段占 %.0f%%，%s。',
      [B.WidthMM, B.Comps, B.Frac * 100, FScene.Verdict(1)])
    + sLineBreak + sLineBreak
    + '判据为什么是三个数而不是一个：' + sLineBreak
    + '宽度说"张开多少"，段数说"是不是一条"，走向说"它往哪边张"。'
    + '只看宽度，0.20 mm 的干缩缝和 0.20 mm 的受力缝会被判成一样；'
    + '补上连续度，两者立刻分开。' + sLineBreak + sLineBreak
    + '平均宽度的算法：最大连通块的面积 ÷ 它自己的长边。'
    + '斜缝会被略微低估，但用于分级足够，而且不受毛刺影响。'
    + sLineBreak + sLineBreak
    + '底栏那三档限宽动的是判定阈值，不动像素：'
    + '放宽到 0.90 mm，同一条竖缝就从"需加固"降成"观察·加密监测"——'
    + '这也是为什么规范里限宽要绑构件类型。');
end;

procedure TCrackShapeForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TCrackShapeForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the comparison card at box size, so it can be compared with
    the Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(520, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(320, PaintCheck.ClientHeight);
    DrawCompare(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TCrackShapeForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TCrackShapeForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TCrackShapeForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TCrackShapeForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
