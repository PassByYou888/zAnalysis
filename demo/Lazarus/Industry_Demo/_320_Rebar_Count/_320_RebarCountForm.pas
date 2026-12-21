unit _320_RebarCountForm;

{

  Window for demo 320 - the bar counter (LCL).

  Ported from S:\Industry_Demo\_320_Rebar_Count\_320_RebarCountForm.pas.

  A pile head on the left, with every blob numbered and the merged one ringed
  in red; the spacing lollipop chart and the acceptance table on the right.
  The dropdown picks which pile is under the glass.

      header
      KPI strip (bars / diameter / clear spacing / cost a pile)
      +------------------------------+----------------------------------+
      | the sawn face, blobs numbered | clearance per pair, then the      |
      | the two-in-one blob ringed    | table the inspector signs          |
      +------------------------------+----------------------------------+

  Port notes:
    * the pile pictures are 520x420 grey bytes from the scene.  The Delphi
      window writes them into a pf24bit ScanLine with TRGBTriple, which this LCL
      does not publish, so they go through a TLazIntfImage row by row in the
      order B,G,R,A (same route as 318 and 319, probe in Temp\probe318);
    * this window has no aligned KPI cells: Layout moves Cell2..Cell4 by
      assigning Left, so the .lfm keeps them absolutely placed and the code does
      the re-flow, exactly as the original does;
    * both paint boxes carry BorderSpacing L2/T36/R2/B2, all four sides;
    * the combo starts on 2# and the index is set in FormShow behind FSilent
      (defect #19); the handler assigns FSel straight from ItemIndex and also
      refreshes the KPI, so the guard stops the first paint from reading a pile
      that Layout has not sized yet.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _320_RebarCountScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  TPilePx = packed record B, G, R, A: Byte; end;
  TPileRow = array[0..RbW - 1] of TPilePx;
  PPileRow = ^TPileRow;

  TRebarCountForm = class(TForm)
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
    FScene: TRebarCountScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FSel: Integer;
    FBmp: array[0..RbPiles - 1] of TBitmap;
    procedure BuildBitmaps;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPhoto(const C: TCanvas; const W, H: Integer);
    procedure DrawCheck(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  RebarCountForm320: TRebarCountForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_320_Rebar_Count';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CGrid: TColor;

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

{ One sawn face: 520x420 grey bytes become a bitmap through an intf image. }
procedure FillPile(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PPileRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> RbW) or (ABmp.Height <> RbH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(RbW, RbH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to RbH - 1 do
      begin
        Row := PPileRow(Img.GetDataLineStart(YY));
        for XX := 0 to RbW - 1 do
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

procedure TRebarCountForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('320 rebar count');
  FOutDir := DemoExeDir;

  CDesk := C_(223, 229, 236);
  CCard := C_(255, 255, 255);
  CRule := C_(204, 212, 222);
  CInk := C_(27, 33, 45);
  CMuted := C_(112, 122, 138);
  CRed := C_(186, 50, 42);
  CGreen := C_(34, 110, 86);
  CBlue := C_(42, 88, 152);
  CAmber := C_(198, 138, 40);
  CGrid := C_(230, 236, 243);

  FScene := TRebarCountScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FSel := 1;
  FillChar(FBmp, SizeOf(FBmp), 0);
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
  CardPhoto.Color := CCard;
  CardCheck.Color := CCard;

  Caption := '320 数筋台 — 桩头切面拍照，一根不落';
  LblTitle.Caption := '数 筋 台';
  LblSub.Caption := '320 · 桩基 · 人工拿着卷尺一根一根点，十四根里漏一根，补强八千';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '桩 头 切 面';
  LblPhotoTag.Caption := '编号是连通块数出来的；红圈那一块里是两根贴在一起的筋';
  LblCheckTitle.Caption := '净 距 与 判 定';
  LblCheckTag.Caption := '规范 25 mm；贴筋的那一对，量出来是负数';

  LblPickCap.Caption := '看哪根桩';
  BtnExport.Caption := '导出清点表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('1# 桩');
  ComboPick.Items.Add('2# 桩');
  ComboPick.Items.Add('3# 桩');
end;

procedure TRebarCountForm.FormDestroy(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to RbPiles - 1 do
    if FBmp[I] <> nil then FBmp[I].Free;
  FScene.Free;
end;

procedure TRebarCountForm.BuildBitmaps;
var
  I: Integer;
begin
  for I := 0 to RbPiles - 1 do
    begin
      if FBmp[I] = nil then
        begin
          FBmp[I] := TBitmap.Create;
          FBmp[I].PixelFormat := pf32bit;
          FBmp[I].SetSize(RbW, RbH);
        end;
      FillPile(FBmp[I], FScene.ImagePtr(I));
    end;
end;

procedure TRebarCountForm.FormShow(Sender: TObject);
begin
  { The picker starts on 2#, set here and not in FormCreate (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 1;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('三根桩的切面都进来了');
end;

procedure TRebarCountForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TRebarCountForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TRebarCountForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，切面跟着缩放');
  FReady := True;
end;

procedure TRebarCountForm.Layout;
var
  W: Integer;
begin
  { The cells are not aligned in this window: the width is halved and the left
    edges are walked, so the four stay in one row without an alLeft chain. }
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
  CardPhoto.Width := W * 52 div 100;
  if CardPhoto.Width < 460 then CardPhoto.Width := 460;
  if CardPhoto.Width > W - 400 then CardPhoto.Width := W - 400;
  if CardPhoto.Width < 240 then CardPhoto.Width := 240;
end;

procedure TRebarCountForm.UpdateKpi;
var
  P: TPileRec;
  MinPair: Double;
  J, IdxA, IdxB: Integer;
begin
  P := FScene.Pile(FSel);

  MinPair := 999;
  IdxA := 0;
  IdxB := 0;
  for J := 0 to P.RingCount - 1 do
    if FScene.PairClear(FSel, J) < MinPair then
      begin
        MinPair := FScene.PairClear(FSel, J);
        IdxA := J + 1;
        IdxB := (J + 1) mod P.RingCount + 1;
      end;

  Cap1.Caption := '数出来的根数';
  Val1.Caption := Format('%d 根', [P.Counted]);
  Det1.Caption := Format('%d 个连通块，差的一根藏在第 %d 块里', [P.BlobCount, P.Merged + 1]);

  Cap2.Caption := '实测直径';
  Val2.Caption := FormatFloat('0.0', P.DiamMM) + ' mm';
  Det2.Caption := Format('单根面积 %.0f px² 反算，设计 Ø25', [P.BarArea]);

  Cap3.Caption := '最小净距';
  Val3.Caption := FormatFloat('0.0', MinPair) + ' mm';
  Det3.Caption := Format('规范 ≥%.0f mm；%d 号与 %d 号环筋贴在一起',
    [FScene.SpecClear, IdxA, IdxB]);

  Cap4.Caption := '一根桩的账';
  Val4.Caption := FormatFloat('0', FScene.PhotoCost) + ' 元';
  Det4.Caption := Format('人工两人 42 分钟要 %.0f 元；补一根筋 8000 元',
    [FScene.ManualCost]);
end;

procedure TRebarCountForm.UpdateStatus(const ANote: string);
var
  P: TPileRec;
begin
  P := FScene.Pile(FSel);
  LblStatus.Caption := Format('%s：布筋 %d 根 · 连通块 %d · 面积法 %d 根 · '
    + 'Ø%.1f · 保护层 %.1f mm · 净距 %.1f mm · 配筋率 %.2f%% ／ %s',
    [ComboPick.Items[FSel], P.Bars, P.BlobCount, P.Counted, P.DiamMM, P.CoverMM,
     P.ClearMM, P.SteelPct, ANote]);
end;

{ ------------------------------------------------------------- the section }

procedure TRebarCountForm.DrawPhoto(const C: TCanvas; const W, H: Integer);
var
  I, ImgW, ImgH, X0, Y0, BX, BY, RR: Integer;
  S: Double;
  P: TPileRec;
  Pen: TColor;
begin
  Box(C, 0, 0, W, H, CCard);
  P := FScene.Pile(FSel);

  ImgW := W - 30;
  ImgH := (ImgW * RbH) div RbW;
  if ImgH > H - 84 then
    begin
      ImgH := H - 84;
      if ImgH < 120 then Exit;
      ImgW := (ImgH * RbW) div RbH;
    end;
  X0 := (W - ImgW) div 2;
  Y0 := 6;
  C.StretchDraw(Rect(X0, Y0, X0 + ImgW, Y0 + ImgH), FBmp[FSel]);

  S := ImgW / RbW;

  { the sawn edge, as a reference the eye can check the cover against }
  C.Brush.Style := bsClear;
  C.Pen.Style := psDash;
  C.Pen.Color := C_(120, 140, 164);
  C.Ellipse(X0 + Round((260 - RbSectionR) * S), Y0 + Round((210 - RbSectionR) * S),
    X0 + Round((260 + RbSectionR) * S), Y0 + Round((210 + RbSectionR) * S));
  C.Pen.Style := psSolid;

  for I := 0 to P.BlobCount - 1 do
    begin
      BX := X0 + Round(P.Blob[I].CX * S);
      BY := Y0 + Round(P.Blob[I].CY * S);
      RR := Max(7, Round((RbBarR + 4) * S));
      Pen := Pick(P.Blob[I].Est > 1, CRed, CGreen);
      C.Pen.Color := Pen;
      C.Pen.Width := Pick(P.Blob[I].Est > 1, 2, 1);
      C.Brush.Style := bsClear;
      C.Ellipse(BX - RR, BY - RR, BX + RR, BY + RR);
      C.Pen.Width := 1;
      SayNum(C, BX + RR + 3, BY - 7, IntToStr(I + 1), 7, CMuted);
      if P.Blob[I].Est > 1 then
        Say(C, BX - 5, BY - 9, IntToStr(P.Blob[I].Est), 11, CRed, True);
    end;

  Seg(C, 14, Y0 + ImgH + 10, W - 14, Y0 + ImgH + 10, CRule);
  Say(C, 14, Y0 + ImgH + 16,
    Format('第 %d 块红了：%.2f 根的面积算一块。%d 块加起来 %d 根，跟图纸对得上。',
    [P.Merged + 1, P.MergedRatio, P.BlobCount, P.Counted]), 9, CInk);
  if Y0 + ImgH + 40 < H then
    Say(C, 14, Y0 + ImgH + 36,
      '切面是同一套光照生成的：混凝土 203 灰、钢筋 54 灰，阈值 120 一刀切开。', 8, CMuted);
end;

{ ---------------------------------------------------- the clearance + table }

procedure TRebarCountForm.DrawCheck(const C: TCanvas; const W, H: Integer);
var
  P: TPileRec;
  AX, AY, AW, RH, I, Y, X, ChartH, TableY, RowH, RIdx: Integer;
  MM: Double;
  Name_: array[0..5] of string;
  Act: array[0..5] of string;
  Spec: array[0..5] of string;
  Good: array[0..5] of Boolean;

  { One acceptance row: name, reading, spec, verdict, then the rule line. }
  procedure Row(const AIndex: Integer);
  var
    YY: Integer;
  begin
    YY := TableY + RowH * AIndex;
    Say(C, 14, YY + 5, Name_[AIndex], 9, CInk);
    SayNum(C, W * 42 div 100, YY + 5, Act[AIndex], 9, CInk);
    SayNum(C, W * 66 div 100, YY + 5, Spec[AIndex], 9, CMuted);
    if Good[AIndex] then
      Say(C, W * 74 div 100, YY + 4, '合格', 9, CGreen)
    else
      Say(C, W * 74 div 100, YY + 4, '不合格', 9, CRed);
    Seg(C, 12, YY + RowH - 2, W - 12, YY + RowH - 2, C_(240, 244, 249));
  end;

begin
  Box(C, 0, 0, W, H, CCard);
  P := FScene.Pile(FSel);

  ChartH := H * 48 div 100;
  AX := 42;
  AY := 24;
  AW := W - AX - 54;
  if AW < 80 then AW := 80;
  RH := (ChartH - AY - 6) div Max(1, P.RingCount);
  if RH > 22 then RH := 22;

  Say(C, 14, 6, '环筋净距（mm）', 9, CMuted);
  SayNum(C, AX + AW, 6, FormatFloat('0', 160), 8, CMuted);

  { the 25 mm rule, drawn once and vertical, so a bar crossing it is a fail }
  Seg(C, AX + Round(AW * FScene.SpecClear / 160), AY - 6,
    AX + Round(AW * FScene.SpecClear / 160), AY + RH * P.RingCount, CRed, 1);

  for I := 0 to P.RingCount - 1 do
    begin
      Y := AY + I * RH;
      MM := FScene.PairClear(FSel, I);
      Seg(C, AX, Y + RH div 2, AX + AW, Y + RH div 2, CGrid);
      SayNum(C, AX - 8, Y + RH div 2 - 7, IntToStr(I + 1), 7, CMuted);
      X := AX + Round(AW * Max(0, MM) / 160);
      if X > AX + AW then X := AX + AW;
      if MM < 0 then
        begin
          Box(C, AX - 5, Y + RH div 2 - 5, AX + 4, Y + RH div 2 + 5, CRed);
          Say(C, AX + 8, Y + RH div 2 - 8, '贴筋', 8, CRed, True);
        end
      else
        begin
          Seg(C, AX, Y + RH div 2, X, Y + RH div 2,
            Pick(MM < FScene.SpecClear, CRed, CGreen), 5);
          SayNum(C, AX + AW + 46, Y + RH div 2 - 7, FormatFloat('0', MM), 8,
            Pick(MM < FScene.SpecClear, CRed, CMuted));
        end;
      Say(C, AX + AW + 30, Y + RH div 2 - 6, '|', 8, CGrid);
    end;

  { the table an inspector actually signs }
  TableY := ChartH + 16;
  RowH := (H - TableY - 12) div 6;
  if RowH > 26 then RowH := 26;
  if RowH < 16 then RowH := 16;

  Say(C, 14, TableY - 14, '项 目', 8, CMuted);
  Say(C, W * 34 div 100, TableY - 14, '实 测', 8, CMuted);
  Say(C, W * 56 div 100, TableY - 14, '规 范', 8, CMuted);
  Say(C, W * 74 div 100, TableY - 14, '判 定', 8, CMuted);

  Name_[0] := '钢筋根数'; Act[0] := Format('%d 根', [P.Counted]);
  Spec[0] := Format('%d 根', [P.Bars]); Good[0] := P.Counted = P.Bars;
  Name_[1] := '钢筋直径'; Act[1] := FormatFloat('0.0', P.DiamMM);
  Spec[1] := 'Ø25'; Good[1] := (P.DiamMM > 24) and (P.DiamMM < 26.5);
  Name_[2] := '保护层'; Act[2] := FormatFloat('0.0', P.CoverMM);
  Spec[2] := '≥50'; Good[2] := P.CoverMM >= 50;
  Name_[3] := '最小净距'; Act[3] := FormatFloat('0.0', P.ClearMM);
  Spec[3] := '≥25'; Good[3] := P.ClearMM >= 25;
  Name_[4] := '配筋率'; Act[4] := FormatFloat('0.00', P.SteelPct) + '%';
  Spec[4] := '≥0.60%'; Good[4] := P.SteelPct >= 0.6;
  Name_[5] := '单桩清点'; Act[5] := FormatFloat('0', FScene.PhotoCost) + ' 元';
  Spec[5] := FormatFloat('0', FScene.ManualCost) + ' 元'; Good[5] := True;

  for RIdx := 0 to 5 do Row(RIdx);
end;

procedure TRebarCountForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TRebarCountForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPhoto(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TRebarCountForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawCheck(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure TRebarCountForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FSel := ComboPick.ItemIndex;
  if FSel < 0 then FSel := 1;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  UpdateStatus('换了一根桩');
end;

procedure TRebarCountForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I, J: Integer;
  P: TPileRec;
  FileName: string;
begin
  FileName := DemoOutFile('bar_count', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('pile,blob,area_px,cx,cy,est_bars,x1,y1,x2,y2');
    for I := 0 to RbPiles - 1 do
      begin
        P := FScene.Pile(I);
        for J := 0 to P.BlobCount - 1 do
          Lines.Add(Format('%d,%d,%d,%d,%d,%d,%d,%d,%d,%d',
            [I + 1, J + 1, P.Blob[J].Area, P.Blob[J].CX, P.Blob[J].CY,
             P.Blob[J].Est, P.Blob[J].X1, P.Blob[J].Y1, P.Blob[J].X2,
             P.Blob[J].Y2]));
      end;
    for I := 0 to RbPiles - 1 do
      begin
        P := FScene.Pile(I);
        Lines.Add(Format('# pile %d bars=%d blobs=%d counted=%d dia=%.2f cover=%.1f '
          + 'clear=%.1f steel=%.2f', [I + 1, P.Bars, P.BlobCount, P.Counted,
          P.DiamMM, P.CoverMM, P.ClearMM, P.SteelPct]));
        for J := 0 to P.RingCount - 1 do
          Lines.Add(Format('# clearance %d %.2f', [J + 1, FScene.PairClear(I, J)]));
      end;
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TRebarCountForm.BtnAboutClick(Sender: TObject);
var
  P: TPileRec;
begin
  P := FScene.Pile(FSel);
  ShowMessage('演示 320 ／ 桩基·桩头钢筋清点' + sLineBreak + sLineBreak
    + Format('%s：图上布筋 %d 根，连通块只数出 %d 块，'
      + '其中一块是 %.2f 根的面积，按面积补回来是 %d 根。',
      [ComboPick.Items[FSel], P.Bars, P.BlobCount, P.MergedRatio, P.Counted])
    + sLineBreak + sLineBreak
    + Format('实测：Ø%.1f mm，保护层 %.1f mm，最小净距 %.1f mm，配筋率 %.2f%%。',
      [P.DiamMM, P.CoverMM, P.ClearMM, P.SteelPct])
    + sLineBreak + sLineBreak
    + '像素是先画出来的：混凝土 203 灰、钢筋 54 灰带一点边缘渐变、'
    + '切缝 148 灰，阈值 120 切出掩膜，八连通标记成块，'
    + '单根面积取块面积的中位数，每块面积除以它四舍五入就是根数。'
    + '两根贴在一起时，连通块少一块，面积法不掉根。' + sLineBreak + sLineBreak
    + '钱的算术：人工两人 42 分钟 63 元，拍照 3 元；'
    + '漏一根筋的补强按 8000 元算，够拍 2666 根桩。'
    + sLineBreak + sLineBreak
    + '自检逐条验过：每根桩的布筋数、连通块恒少一块、缺口块是 1.7~2.15 根的面积、'
    + '面积法还原根数、直径与保护层读数、贴筋对的净距为负、其余对开路、'
    + '上色面积与根数吻合、配筋率落在桩的区间、没有钢筋跑到切面外。');
end;

procedure TRebarCountForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TRebarCountForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the section card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel (703x640 at the default window). }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(320, PaintPhoto.ClientHeight);
    DrawPhoto(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TRebarCountForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TRebarCountForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TRebarCountForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TRebarCountForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
