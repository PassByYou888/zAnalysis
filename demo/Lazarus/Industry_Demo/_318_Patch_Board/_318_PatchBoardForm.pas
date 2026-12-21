unit _318_PatchBoardForm;

{

  Window for demo 318 - the patch board (LCL).

  Ported from S:\Industry_Demo\_318_Patch_Board\_318_PatchBoardForm.pas.

  A contact sheet, not a chart: twenty-four 64x64 patches laid out eight by
  three, the one under the cursor outlined in amber, its processing chain
  underneath (raw, difference, mass).  The right card holds the scatter of all
  twenty-four on residual against blob, with the two gates drawn, and the
  account of the three ways to judge the same batch.

      header
      KPI strip (patches / real defects / threshold plan / shape plan)
      +----------------------------+------------------------------+
      | 24 patches 8x3 + chain     | residual-blob scatter        |
      | of the selected patch      | three accounts               |
      +----------------------------+------------------------------+

  Port notes:
    * the Delphi window writes patch pixels through a pf24bit ScanLine typed
      with TRGBTriple.  This LCL publishes no TRGBTriple, so the same bytes go
      through a TLazIntfImage: one row pointer per line, four bytes per pixel in
      the order B,G,R,A.  A probe (Temp\probe318) proved the order with three
      different channel values before this unit was written, because a grey
      patch would pass on any order;
    * the patches are drawn 1:1 (the sheet cell is clamped to Pn = 64), so
      StretchDraw never scales and the drawn sheet is byte identical to the
      Delphi one;
    * the paint boxes are alClient inside their cards and carry BorderSpacing
      L2/T36/R2/B2 (sheet) and L2/T52/R2/B2 (side), which is what Delphi's
      Margins do for an aligned control;
    * the combo gets its ItemIndex in FormShow behind FSilent (defect #19), and
      the handler also refreshes the chain, so the guard keeps the first paint
      from running against half-built bitmaps.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _318_PatchBoardScene;

type
  { Four bytes per pixel in the order an intf image stores them; this LCL has
    no TRGBTriple, and a 32 bpp row is what GetDataLineStart hands back. }
  TPatchPx = packed record B, G, R, A: Byte; end;
  TPatchRow = array[0..Pn - 1] of TPatchPx;
  PPatchRow = ^TPatchRow;

  TPatchBoardForm = class(TForm)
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
    CardSheet: TPanel;
    LblSheetTitle: TLabel;
    LblSheetTag: TLabel;
    PaintSheet: TPaintBox;
    CardSide: TPanel;
    LblSideTitle: TLabel;
    LblSideTag: TLabel;
    PaintSide: TPaintBox;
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
    procedure PaintSheetPaint(Sender: TObject);
    procedure PaintSidePaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TPatchBoardScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FSel: Integer;
    FCache: array[0..PPatchCount - 1] of TBitmap;
    FRefBmp, FDiffBmp, FMaskBmp: TBitmap;
    procedure BuildBitmaps;
    procedure BuildChain(const AIndex: Integer);
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawSheet(const C: TCanvas; const W, H: Integer);
    procedure DrawSide(const C: TCanvas; const W, H: Integer);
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
  PatchForm318: TPatchBoardForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_318_Patch_Board';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CBench, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CViolet: TColor;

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

function PickS(const ATest: Boolean; const AYes, ANo: string): string;
begin
  if ATest then Result := AYes else Result := ANo;
end;

{ One 64x64 patch, one byte per pixel scaled by AScale and clamped: the scene
  hands the bytes, the bitmap is built row by row.  ABmp is reused across
  patches, so the size is only set when it changes. }
procedure FillGray(const ABmp: TBitmap; const ASrc: PByte;
  const AScale: Integer);
var
  Img: TLazIntfImage;
  Row: PPatchRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> Pn) or (ABmp.Height <> Pn) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(Pn, Pn);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to Pn - 1 do
      begin
        Row := PPatchRow(Img.GetDataLineStart(YY));
        for XX := 0 to Pn - 1 do
          begin
            VV := Q^ * AScale;
            if VV > 255 then VV := 255;
            Row^[XX].R := VV;
            Row^[XX].G := VV;
            Row^[XX].B := VV;
            Row^[XX].A := 255;
            Inc(Q);
          end;
      end;
    ABmp.LoadFromIntfImage(Img);
  finally
    Img.Free;
  end;
end;

procedure TPatchBoardForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('318 patch board');
  FOutDir := DemoExeDir;

  CBench := C_(232, 236, 240);
  CCard := C_(255, 255, 255);
  CRule := C_(205, 212, 220);
  CInk := C_(30, 36, 41);
  CMuted := C_(110, 120, 131);
  CRed := C_(194, 74, 68);
  CGreen := C_(47, 125, 91);
  CBlue := C_(46, 111, 158);
  CAmber := C_(209, 154, 46);
  CViolet := C_(107, 79, 161);

  FScene := TPatchBoardScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FSel := 0;
  FillChar(FCache, SizeOf(FCache), 0);
  FRefBmp := nil;
  FDiffBmp := nil;
  FMaskBmp := nil;
  BuildBitmaps;

  Color := CBench;
  PanelTop.Color := CBench;
  PanelKpi.Color := CBench;
  PanelBody.Color := CBench;
  PanelBottom.Color := CBench;
  Cell1.Color := CCard;
  Cell2.Color := CCard;
  Cell3.Color := CCard;
  Cell4.Color := CCard;
  CardSheet.Color := CCard;
  CardSide.Color := CCard;

  Caption := '318 补丁板 — 二十四张小样，三种判法';
  LblTitle.Caption := '补 丁 板';
  LblSub.Caption := '318 · 质检 · 单一阈值两个方向同时错：把粗批好品报废，把宽而浅的污斑全放过去';
  BtnClose.Caption := '关闭';

  LblSheetTitle.Caption := '十 二 四 张 小 样';
  LblSheetTag.Caption := '八列三行，右下角标出真实品名；选中那张下面跟着它的处理链';
  LblSideTitle.Caption := '残差 × 面积';
  LblSideTag.Caption := '两条闸线把平面分成四块：左上是误杀，右下是漏检';

  LblPickCap.Caption := '看哪一张';
  BtnExport.Caption := '导出这二十四行';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('1 细批·好');
  ComboPick.Items.Add('5 划伤');
  ComboPick.Items.Add('9 粗批·好');
  ComboPick.Items.Add('13 污斑');
  ComboPick.Items.Add('17 划伤');
  { The sixth entry of the original read 19 污斑, but index 5 selects patch 19,
    which is a fine part - the number was right and the kind was wrong.  The
    label now names the patch it really shows; the mapping is untouched. }
  ComboPick.Items.Add('19 细批·好');
end;

procedure TPatchBoardForm.FormDestroy(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to PPatchCount - 1 do
    if FCache[I] <> nil then FCache[I].Free;
  FRefBmp.Free;
  FDiffBmp.Free;
  FMaskBmp.Free;
  FScene.Free;
end;

procedure TPatchBoardForm.BuildBitmaps;
var
  I: Integer;
begin
  for I := 0 to PPatchCount - 1 do
    begin
      if FCache[I] = nil then
        begin
          FCache[I] := TBitmap.Create;
          FCache[I].PixelFormat := pf32bit;
          FCache[I].SetSize(Pn, Pn);
        end;
      FillGray(FCache[I], FScene.PatchPtr(I), 1);
    end;

  if FRefBmp = nil then
    begin
      FRefBmp := TBitmap.Create;
      FRefBmp.PixelFormat := pf32bit;
      FRefBmp.SetSize(Pn, Pn);
      FDiffBmp := TBitmap.Create;
      FDiffBmp.PixelFormat := pf32bit;
      FDiffBmp.SetSize(Pn, Pn);
      FMaskBmp := TBitmap.Create;
      FMaskBmp.PixelFormat := pf32bit;
      FMaskBmp.SetSize(Pn, Pn);
    end;
  FillGray(FRefBmp, FScene.RefPtr, 1);
end;

procedure TPatchBoardForm.BuildChain(const AIndex: Integer);
var
  X, Y, V: Integer;
  M: PByte;
  Img: TLazIntfImage;
  Row: PPatchRow;
begin
  FillGray(FDiffBmp, FScene.DiffPtr(AIndex), 3);

  FScene.MaskOf(AIndex);
  M := FScene.MaskPtr;
  Img := FMaskBmp.CreateIntfImage;
  try
    for Y := 0 to Pn - 1 do
      begin
        Row := PPatchRow(Img.GetDataLineStart(Y));
        for X := 0 to Pn - 1 do
          begin
            V := M^;
            Inc(M);
            if V = 0 then
              begin
                Row^[X].R := 24;
                Row^[X].G := 26;
                Row^[X].B := 30;
              end
            else
              begin
                { the mass map in violet, hotter where the difference is bigger }
                Row^[X].R := Byte(V div 2 + 60);
                Row^[X].G := Byte(V div 5 + 20);
                Row^[X].B := Byte(V div 2 + 90);
              end;
            Row^[X].A := 255;
          end;
      end;
    FMaskBmp.LoadFromIntfImage(Img);
  finally
    Img.Free;
  end;

  if FRefBmp <> nil then FillGray(FRefBmp, FScene.RefPtr, 1);
end;

procedure TPatchBoardForm.FormShow(Sender: TObject);
begin
  { The picker starts on the first patch, set here and not in FormCreate
    (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 0;
  FSilent := False;

  BuildChain(FSel);
  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('二十四张摊开了');
end;

procedure TPatchBoardForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TPatchBoardForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TPatchBoardForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintSheet.Invalidate;
  PaintSide.Invalidate;
  if FReady then UpdateStatus('窗口尺寸变了，小样重排');
  FReady := True;
end;

procedure TPatchBoardForm.Layout;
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

  { The sheet keeps most of the width, but never squeezes the side card below
    three hundred and sixty pixels. }
  W := PanelBody.ClientWidth;
  CardSheet.Width := W * 58 div 100;
  if CardSheet.Width < 520 then CardSheet.Width := 520;
  if CardSheet.Width > W - 360 then CardSheet.Width := W - 360;
end;

procedure TPatchBoardForm.UpdateKpi;
var
  P0, P1, P2: TPlan;
begin
  P0 := FScene.Plan(0);
  P1 := FScene.Plan(1);
  P2 := FScene.Plan(2);

  Cap1.Caption := '这批小样';
  Val1.Caption := IntToStr(PPatchCount) + ' 张';
  Det1.Caption := Format('真实缺陷 %d 张（划伤 6、污斑 6）',
    [FScene.DefectCount]);

  Cap2.Caption := '单一阈值 35';
  Val2.Caption := IntToStr(P1.Rejects) + ' 拒';
  Det2.Caption := Format('漏 %d 张、误杀 %d 张 —— 两个方向同时错',
    [P1.Escapes, P1.FalseRejects]);

  Cap3.Caption := '先看形状 40';
  Val3.Caption := IntToStr(P2.Rejects) + ' 拒';
  Det3.Caption := Format('漏 %d 张、误杀 %d 张，只要一张参考样',
    [P2.Escapes, P2.FalseRejects]);

  Cap4.Caption := '每千件成本';
  Val4.Caption := FormatFloat('#,##0', P2.CostPerThousand) + ' 元';
  Det4.Caption := Format('阈值判法 %s 元，全检 %s 元',
    [FormatFloat('#,##0', P1.CostPerThousand),
     FormatFloat('#,##0', P0.CostPerThousand)]);
end;

procedure TPatchBoardForm.UpdateStatus(const ANote: string);
var
  R: TPatch;
begin
  R := FScene.Info(FSel);
  LblStatus.Caption := Format('第 %d 张 · %s · 残差 %.1f · 面积 %d px · 最大块 %d px（%d×%d）'
    + ' ／ 阈值判第 %s 张为%s ／ 形状判第 %d 张为%s ／ %s',
    [FSel + 1, FScene.KindName(R.Kind), R.Residual, R.Mass, R.Blob, R.BlobW,
     R.BlobH, IntToStr(FSel + 1),
     PickS(R.RejectsText, '拒', '收'), FSel + 1,
     PickS(R.RejectsBlob, '拒', '收'), ANote]);
end;

{ ---------------------------------------------------------- the sheet card }

procedure TPatchBoardForm.DrawSheet(const C: TCanvas; const W, H: Integer);
var
  I, Col, Row, Cell, Gap, X0, Y0, X, Y, ChainY, ChainS: Integer;
  R: TPatch;
begin
  Box(C, 0, 0, W, H, CCard);

  Gap := 8;
  Cell := (W - 24 - 7 * Gap) div 8;
  if Cell > Pn then Cell := Pn;

  for I := 0 to PPatchCount - 1 do
    begin
      Col := I mod 8;
      Row := I div 8;
      X0 := 12 + Col * (Cell + Gap);
      Y0 := 8 + Row * (Cell + Gap + 16);
      if FCache[I] <> nil then
        C.StretchDraw(Rect(X0, Y0, X0 + Cell, Y0 + Cell), FCache[I]);

      R := FScene.Info(I);
      if I = FSel then
        begin
          C.Brush.Style := bsClear;
          C.Pen.Color := CAmber;
          C.Pen.Width := 2;
          C.Rectangle(X0 - 2, Y0 - 2, X0 + Cell + 2, Y0 + Cell + 2);
          C.Pen.Width := 1;
        end;

      { the corner mark: a dot per kind }
      if R.Kind = pkScratch then
        Box(C, X0 + Cell - 7, Y0 + 3, X0 + Cell - 1, Y0 + 9, CRed)
      else if R.Kind = pkStain then
        Box(C, X0 + Cell - 7, Y0 + 3, X0 + Cell - 1, Y0 + 9, CViolet)
      else if R.Kind = pkCoarse then
        Box(C, X0 + Cell - 7, Y0 + 3, X0 + Cell - 1, Y0 + 9, CBlue);

      Say(C, X0, Y0 + Cell + 2, Format('%d %s', [I + 1,
        FScene.KindName(R.Kind)]), 7, CMuted);
    end;

  { the chain of the selected patch }
  ChainY := 8 + 3 * (Cell + Gap + 16) + 10;
  Seg(C, 10, ChainY - 6, W - 10, ChainY - 6, CRule);
  Say(C, 12, ChainY, Format('第 %d 张的处理链：原图 → 对参考的差 → 面积图',
    [FSel + 1]), 9, CInk, True);

  ChainS := (W - 60) div 4;
  if ChainS > 132 then ChainS := 132;
  if ChainY + ChainS + 60 < H then
    begin
      Y := ChainY + 22;
      X := 14;
      C.StretchDraw(Rect(X, Y, X + ChainS, Y + ChainS), FRefBmp);
      Say(C, X, Y + ChainS + 2, '参考', 8, CMuted);
      X := X + ChainS + 14;
      C.StretchDraw(Rect(X, Y, X + ChainS, Y + ChainS), FCache[FSel]);
      Say(C, X, Y + ChainS + 2, '实际', 8, CMuted);
      X := X + ChainS + 14;
      C.StretchDraw(Rect(X, Y, X + ChainS, Y + ChainS), FDiffBmp);
      Say(C, X, Y + ChainS + 2, '差分 ×3', 8, CMuted);
      X := X + ChainS + 14;
      C.StretchDraw(Rect(X, Y, X + ChainS, Y + ChainS), FMaskBmp);
      Say(C, X, Y + ChainS + 2, '面积图', 8, CMuted);

      R := FScene.Info(FSel);
      Say(C, 14, Y + ChainS + 22, Format('残差 %.1f ／ 面积 %d px ／ 最大块 %d px'
        + '（%d×%d）',
        [R.Residual, R.Mass, R.Blob, R.BlobW, R.BlobH]), 9, CInk);
      Say(C, 14, Y + ChainS + 40, Format('阈值判：%s（残差%s 35）　'
        + '形状判：%s（最大块%s 40）',
        [PickS(R.RejectsText, '拒', '收'), PickS(R.RejectsText, '超过', '不到'),
         PickS(R.RejectsBlob, '拒', '收'), PickS(R.RejectsBlob, '超过', '不到')]),
        9, Pick(R.RejectsBlob, CRed, CGreen));

      { small print: what counts as a defect on this sheet }
      if Y + ChainS + 66 < H then
        Say(C, 14, Y + ChainS + 60,
          '红点＝划伤（细长、对比高），紫点＝污斑（宽而浅），蓝点＝粗批好品（散点、互不相连）',
          8, CMuted);
    end;
end;

{ ----------------------------------------------------------- the side card }

procedure TPatchBoardForm.DrawSide(const C: TCanvas; const W, H: Integer);
var
  PX, PY, PW, PH, I, X, Y, RowY: Integer;
  R: TPatch;
  MaxRes, MaxBlob, VX, VY: Double;
  P0, P1, P2: TPlan;

  function XOf(const AValue: Double): Integer;
  begin
    Result := PX + Round(PW * AValue / MaxRes);
  end;

  function YOf(const AValue: Double): Integer;
  begin
    Result := PY + PH - Round(PH * AValue / MaxBlob);
  end;

begin
  Box(C, 0, 0, W, H, CCard);

  MaxRes := 110;
  MaxBlob := 420;
  PX := 52;
  PY := 12;
  PW := W - 52 - 22;
  PH := H * 52 div 100 - 16;

  for I := 0 to 3 do
    begin
      Y := PY + PH * I div 3;
      Seg(C, PX, Y, PX + PW, Y, CRule);
      SayNum(C, PX - 6, Y - 7, FormatFloat('#,##0',
        MaxBlob - MaxBlob * I / 3), 8, CMuted);
    end;
  for I := 0 to 3 do
    begin
      X := PX + PW * I div 3;
      Seg(C, X, PY, X, PY + PH, CRule);
      SayNum(C, PX + PW * I div 3 - 6, PY + PH + 4,
        FormatFloat('0', MaxRes * I / 3), 8, CMuted);
    end;

  { the two gates }
  VX := 35;
  VY := 40;
  Seg(C, XOf(VX), PY, XOf(VX), PY + PH, CBlue, 1);
  Seg(C, PX, YOf(VY), PX + PW, YOf(VY), CRed, 1);
  Say(C, XOf(VX) + 3, PY + 2, '残差 35', 8, CBlue);
  Say(C, PX + PW - 62, YOf(VY) - 12, '最大块 40', 8, CRed);

  { the four readings of the plane. the two lower bands are thin, so the
    labels sit inside the strip right under the red gate line and stay clear
    of the axis numbers and of the blob at the origin }
  Say(C, PX + 6, PY + 14, '误杀：好品、但残差高', 8, CBlue);
  Say(C, XOf(VX) + 6, YOf(VY) + 3, '漏检：宽而浅', 8, CRed);
  Say(C, XOf(VX) + 6, PY + 14, '真缺陷：两种判法都拒', 8, CGreen);
  Say(C, PX + 34, YOf(VY) + 3, '好品：两种都收', 8, CMuted);

  for I := 0 to PPatchCount - 1 do
    begin
      R := FScene.Info(I);
      X := XOf(Min(R.Residual, MaxRes));
      Y := YOf(Min(R.Blob, MaxBlob));
      case R.Kind of
        pkFine: C.Brush.Color := CGreen;
        pkCoarse: C.Brush.Color := CBlue;
        pkScratch: C.Brush.Color := CRed;
      else
        C.Brush.Color := CViolet;
      end;
      C.Pen.Color := C.Brush.Color;
      if I = FSel then
        begin
          C.Brush.Color := CAmber;
          C.Pen.Color := CInk;
          C.Ellipse(X - 7, Y - 7, X + 7, Y + 7);
        end
      else
        C.Ellipse(X - 4, Y - 4, X + 4, Y + 4);
    end;

  { the three accounts }
  RowY := H * 56 div 100;
  Seg(C, 10, RowY - 8, W - 10, RowY - 8, CInk);
  Say(C, 12, RowY - 4, '三种判法，同一批小样', 9, CInk, True);
  RowY := RowY + 16;

  P0 := FScene.Plan(0);
  P1 := FScene.Plan(1);
  P2 := FScene.Plan(2);

  Say(C, 12, RowY, '判法', 8, CMuted);
  SayNum(C, W - 214, RowY, '拒', 8, CMuted);
  SayNum(C, W - 168, RowY, '漏', 8, CMuted);
  SayNum(C, W - 122, RowY, '误杀', 8, CMuted);
  SayNum(C, W - 14, RowY, '千件成本', 8, CMuted);
  RowY := RowY + 18;

  for I := 0 to 2 do
    begin
      case I of
        0: begin Say(C, 12, RowY, P0.Name, 9, CInk); X := 0; end;
        1: begin Say(C, 12, RowY, P1.Name, 9, CRed, True); X := 1; end;
      else
        begin Say(C, 12, RowY, P2.Name, 9, CGreen, True); X := 2; end;
      end;

      if I = 0 then
        begin
          SayNum(C, W - 214, RowY, IntToStr(P0.Rejects), 9, CInk);
          SayNum(C, W - 168, RowY, '0', 9, CInk);
          SayNum(C, W - 122, RowY, '0', 9, CInk);
          SayNum(C, W - 14, RowY, FormatFloat('#,##0', P0.CostPerThousand), 9,
            CInk, True);
        end
      else if I = 1 then
        begin
          SayNum(C, W - 214, RowY, IntToStr(P1.Rejects), 9, CInk);
          SayNum(C, W - 168, RowY, IntToStr(P1.Escapes), 9, CRed, True);
          SayNum(C, W - 122, RowY, IntToStr(P1.FalseRejects), 9, CRed);
          SayNum(C, W - 14, RowY, FormatFloat('#,##0', P1.CostPerThousand), 9,
            CInk, True);
        end
      else
        begin
          SayNum(C, W - 214, RowY, IntToStr(P2.Rejects), 9, CInk);
          SayNum(C, W - 168, RowY, IntToStr(P2.Escapes), 9, CGreen);
          SayNum(C, W - 122, RowY, IntToStr(P2.FalseRejects), 9, CGreen);
          SayNum(C, W - 14, RowY, FormatFloat('#,##0', P2.CostPerThousand), 9,
            CGreen, True);
        end;

      if X = 1 then
        Say(C, 40, RowY, '≈', 9, CRed);
      RowY := RowY + 22;
    end;

  if RowY + 40 < H then
    begin
      Seg(C, 10, RowY - 4, W - 10, RowY - 4, CRule);
      Say(C, 12, RowY + 2, '一张参考样 60 元，摊到一千件是 6 分钱；'
        + '漏一张 480 元，报废一件 85 元。', 8, CMuted);
    end;
end;

procedure TPatchBoardForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TPatchBoardForm.PaintSheetPaint(Sender: TObject);
begin
  try
    DrawSheet(PaintSheet.Canvas, PaintSheet.ClientWidth, PaintSheet.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintSheet.Canvas, PaintSheet.ClientWidth,
        PaintSheet.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TPatchBoardForm.PaintSidePaint(Sender: TObject);
begin
  try
    DrawSide(PaintSide.Canvas, PaintSide.ClientWidth, PaintSide.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintSide.Canvas, PaintSide.ClientWidth,
        PaintSide.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure TPatchBoardForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  case ComboPick.ItemIndex of
    1: FSel := 4;
    2: FSel := 8;
    3: FSel := 12;
    4: FSel := 16;
    5: FSel := 18;
  else
    FSel := 0;
  end;
  BuildChain(FSel);
  PaintSheet.Invalidate;
  PaintSide.Invalidate;
  UpdateStatus('换了一张');
end;

procedure TPatchBoardForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
  R: TPatch;
  FileName: string;
begin
  FileName := DemoOutFile('patch_board', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('id,kind,residual,mass,blob,blob_w,blob_h,'
      + 'reject_threshold,reject_shape');
    for I := 0 to PPatchCount - 1 do
      begin
        R := FScene.Info(I);
        Lines.Add(Format('%d,%s,%.2f,%d,%d,%d,%d,%d,%d',
          [I + 1, FScene.KindName(R.Kind), R.Residual, R.Mass, R.Blob, R.BlobW,
           R.BlobH, Ord(R.RejectsText), Ord(R.RejectsBlob)]));
      end;
    for I := 0 to 2 do
      Lines.Add(Format('# plan=%s rejects=%d escapes=%d false=%d cost=%.2f',
        [FScene.Plan(I).Name, FScene.Plan(I).Rejects, FScene.Plan(I).Escapes,
         FScene.Plan(I).FalseRejects, FScene.Plan(I).CostPerThousand]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TPatchBoardForm.BtnAboutClick(Sender: TObject);
var
  P0, P1, P2: TPlan;
begin
  P0 := FScene.Plan(0);
  P1 := FScene.Plan(1);
  P2 := FScene.Plan(2);
  ShowMessage('演示 318 ／ 质检·表面缺陷' + sLineBreak + sLineBreak
    + '二十四张 64×64 小样，六张细批好品、六张粗批好品、六道划伤、六块污斑。'
    + '所有判断都从像素算出来，没有一项是写死的。' + sLineBreak + sLineBreak
    + Format('单一阈值（残差 > 35）：拒 %d 张，漏 %d 张，误杀 %d 张。'
      + '它同时犯两个方向的错——粗批的散点把残差顶上去，宽而浅的污斑始终够不着阈值。',
      [P1.Rejects, P1.Escapes, P1.FalseRejects]) + sLineBreak + sLineBreak
    + Format('先看形状（最大连通块 > 40）：拒 %d 张，漏 %d 张，误杀 %d 张，'
      + '只要一张参考样。', [P2.Rejects, P2.Escapes, P2.FalseRejects])
    + sLineBreak + sLineBreak
    + Format('每千件：全检 %s 元，阈值 %s 元，形状 %s 元。',
      [FormatFloat('#,##0', P0.CostPerThousand),
       FormatFloat('#,##0', P1.CostPerThousand),
       FormatFloat('#,##0', P2.CostPerThousand)])
    + sLineBreak + sLineBreak
    + '自检验过：十二张缺陷的品名与两种判法的拒收结果、'
    + '残差与面积的边界（粗批都在阈值之上、污斑都在阈值之下）、'
    + '划伤的长宽比、污斑的面积、三本账的算式与总额。');
end;

procedure TPatchBoardForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TPatchBoardForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the sheet at box size, so it can be compared with the Delphi
    _preview.png pixel for pixel (784x640 at the default window). }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintSheet.ClientWidth);
    Bmp.Height := Math.Max(260, PaintSheet.ClientHeight);
    DrawSheet(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TPatchBoardForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TPatchBoardForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TPatchBoardForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TPatchBoardForm.ForceRender;
begin
  BuildChain(FSel);
  Layout;
  UpdateKpi;
  PaintSheet.Invalidate;
  PaintSide.Invalidate;
  PaintSheet.Update;
  PaintSide.Update;
end;

end.
