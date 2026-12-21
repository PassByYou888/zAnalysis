unit _324_FabricHoleForm;

{

  Window for demo 324 - the hole bench (LCL).

  Ported from S:\Industry_Demo\_324_Fabric_Holes\_324_FabricHoleForm.pas.

  The panel is drawn full width across the top of the body, the hole table and
  the three-cut sweep sit under it, so the eye goes fabric first and numbers
  second.  Dropping the cut loosens the mask and the four knitting holes in the
  row join up - the table shrinks by three rows and a third big hole appears.

      header
      KPI strip (holes / big / worst / verdict)
      +-----------------------------------------------------+
      | the whole 640x420 panel, holes circled and numbered |
      +-----------------------------------------------------+
      | hole table                     | three-cut sweep     |
      +-----------------------------------------------------+

  Port notes:
    * this is the first demo in the batch whose two cards are stacked instead
      of side by side.  The .dfm still carries Align = alLeft on CardPhoto and
      Align = alClient on CardCheck, and the original gets the stacked look by
      overwriting Left/Top/Width/Height after the align pass has run - a race
      that LCL loses, because it realigns an aligned child when the parent
      changes size.  Layout therefore parks both cards on alNone first and then
      writes the same four numbers the original writes, so the geometry on
      screen is the same 1360 x 900 arrangement the VCL window shows;
    * the panel is 640x420 grey bytes from the scene.  The Delphi window writes
      them into a pf24bit ScanLine with TRGBTriple, which LCL does not publish,
      so they go through a TLazIntfImage in the order B,G,R,A (same route as
      318 to 323);
    * PaintPhoto carries BorderSpacing L2/T36/R2/B2, all four sides - in the
      .dfm that is AlignWithMargins plus Margins, which LCL spells differently;
    * the combo starts on the standard cut (index 1) and the index is set in
      FormShow behind FSilent (defect #19).  The handler re-detects the whole
      panel, so the guard keeps the first paint from running a detection before
      Layout has sized the cards.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _324_FabricHoleScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  THolePx = packed record B, G, R, A: Byte; end;
  THoleRow = array[0..HoW - 1] of THolePx;
  PHoleRow = ^THoleRow;

  THoleForm324 = class(TForm)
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
    FScene: TFabricHoleScene;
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
    procedure DrawPanel(const C: TCanvas; const W, H: Integer);
    procedure DrawTable(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  FabricHoleForm324: THoleForm324;

implementation

{$R *.lfm}

const
  DemoFolder = '_324_Fabric_Holes';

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

function HoleColor(const ABig: Boolean): TColor;
begin
  if ABig then Result := CRed else Result := CAmber;
end;

{ The whole close-up: 640x420 grey bytes become a bitmap through an intf image. }
procedure FillPanel(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PHoleRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> HoW) or (ABmp.Height <> HoH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(HoW, HoH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to HoH - 1 do
      begin
        Row := PHoleRow(Img.GetDataLineStart(YY));
        for XX := 0 to HoW - 1 do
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

procedure THoleForm324.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('324 fabric holes');
  FOutDir := DemoExeDir;

  CDesk := C_(238, 237, 233);
  CCard := C_(255, 255, 255);
  CRule := C_(214, 212, 206);
  CInk := C_(32, 31, 29);
  CMuted := C_(120, 116, 110);
  CRed := C_(176, 48, 38);
  CGreen := C_(40, 108, 74);
  CBlue := C_(44, 80, 136);
  CAmber := C_(184, 124, 36);

  FScene := TFabricHoleScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FBmp := TBitmap.Create;
  FBmp.PixelFormat := pf32bit;
  FBmp.SetSize(HoW, HoH);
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

  Caption := '324 破洞台 — 暗的不一定是洞，小的一定不是';
  LblTitle.Caption := '破 洞 台';
  LblSub.Caption := '324 · 针织物 · 一张 640×420 的近景，十处暗区，只有两处是洞';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '整 幅 布 面';
  LblPhotoTag.Caption := '红圈是 45 px 以上的真洞，黄圈是编织孔；编号按面积大小排';
  LblCheckTitle.Caption := '孔 表 与 阈 值 扫 描';
  LblCheckTag.Caption := '左边一张表，右边三根柱：把阈值松一格，表就短三行';

  LblPickCap.Caption := '检测阈值';
  BtnExport.Caption := '导出孔表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('松 ' + IntToStr(FScene.CutOf(0)));
  ComboPick.Items.Add('标准 ' + IntToStr(FScene.CutOf(1)));
  ComboPick.Items.Add('紧 ' + IntToStr(FScene.CutOf(2)));
end;

procedure THoleForm324.FormDestroy(Sender: TObject);
begin
  FBmp.Free;
  FScene.Free;
end;

procedure THoleForm324.BuildBitmap;
begin
  FillPanel(FBmp, FScene.ImagePtr);
end;

procedure THoleForm324.FormShow(Sender: TObject);
begin
  { The picker starts on the standard cut, set here and not in FormCreate
    (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 1;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('默认按标准阈值看');
end;

procedure THoleForm324.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure THoleForm324.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure THoleForm324.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，布面和表重新排版');
  FReady := True;
end;

procedure THoleForm324.Layout;
var
  H, Split: Integer;
begin
  { Both cards are aligned in the .dfm; parking them on alNone first is what
    makes the stacked geometry stick in LCL (see the port notes at the top). }
  CardPhoto.Align := alNone;
  CardCheck.Align := alNone;

  H := PanelBody.ClientHeight;
  CardPhoto.Left := 0;
  CardPhoto.Top := 0;
  CardPhoto.Width := PanelBody.ClientWidth;
  Split := H * 56 div 100;
  if Split < 200 then Split := 200;
  if Split > H - 150 then Split := H - 150;
  CardPhoto.Height := Split - 8;
  CardCheck.Left := 0;
  CardCheck.Top := Split;
  CardCheck.Width := PanelBody.ClientWidth;
  CardCheck.Height := H - Split;

  { The KPI cells are not aligned either: the width is quartered and the left
    edges are walked, so the four stay in one row without an alLeft chain. }
  H := PanelKpi.ClientWidth - 24;
  if H < 320 then H := 320;
  H := H div 4;
  Cell1.Width := H;
  Cell2.Width := H;
  Cell3.Width := H;
  Cell4.Width := H;
  Cell2.Left := Cell1.Left + H;
  Cell3.Left := Cell2.Left + H;
  Cell4.Left := Cell3.Left + H;
end;

procedure THoleForm324.UpdateKpi;
var
  I: Integer;
  Worst: Double;
begin
  Worst := 0;
  for I := 0 to FScene.Count - 1 do
    if FScene.Hole(I).EqDia > Worst then Worst := FScene.Hole(I).EqDia;

  Cap1.Caption := '检出暗区';
  Val1.Caption := Format('%d 处', [FScene.Count]);
  Det1.Caption := '面积小于 24 px 的织机灰尘已经剔掉';

  Cap2.Caption := '真正的洞';
  Val2.Caption := Format('%d 处', [FScene.BigCount]);
  Det2.Caption := '当量直径过 45 px，按 0.15 mm/px 是 6.8 mm';

  Cap3.Caption := '最大当量径';
  Val3.Caption := FormatFloat('0.0', Worst) + ' px';
  Det3.Caption := FormatFloat('0.0', Worst * HoMMPerPx) + ' mm 的窟窿';

  Cap4.Caption := '判定';
  Val4.Caption := FScene.Verdict;
  Det4.Caption := '两个大洞就是 C 等，缝之前就得拦下来';
end;

procedure THoleForm324.UpdateStatus(const ANote: string);
begin
  LblStatus.Caption := Format('%s（%d 灰阶）：%d 处暗区，%d 处真洞，%s —— %s',
    [FScene.LevelName(FScene.Level), FScene.CutOf(FScene.Level), FScene.Count,
     FScene.BigCount, FScene.Verdict, ANote]);
end;

{ --------------------------------------------------------------- the panel }

procedure THoleForm324.DrawPanel(const C: TCanvas; const W, H: Integer);
var
  I, SW, SH, X0, Y0, CX, CY, RR, TX, TY: Integer;
  Sc: Double;
  R: THoleRec;
begin
  Box(C, 0, 0, W, H, CCard);

  SW := W - 24;
  SH := SW * HoH div HoW;
  if SH > H - 46 then
    begin
      SH := H - 46;
      SW := SH * HoW div HoH;
    end;
  if (SW < 60) or (SH < 40) then Exit;

  X0 := (W - SW) div 2;
  Y0 := 26;
  C.StretchDraw(Rect(X0, Y0, X0 + SW, Y0 + SH), FBmp);
  C.Brush.Style := bsClear;
  C.Pen.Color := CRule;
  C.Rectangle(X0 - 1, Y0 - 1, X0 + SW + 1, Y0 + SH + 1);

  Sc := SW / HoW;

  for I := 0 to FScene.Count - 1 do
    begin
      R := FScene.Hole(I);
      CX := X0 + Round(R.CX * Sc);
      CY := Y0 + Round(R.CY * Sc);
      RR := Math.Max(4, Round(R.EqDia / 2 * Sc) + 4);
      C.Brush.Style := bsClear;
      C.Pen.Color := HoleColor(R.Big);
      C.Pen.Width := Pick(R.Big, 2, 1);
      C.Ellipse(CX - RR, CY - RR, CX + RR, CY + RR);
      C.Pen.Width := 1;

      if R.Big then
        begin
          TX := CX + RR + 2;
          TY := CY - 16;
          if TX > X0 + SW - 26 then TX := CX - RR - 20;
          if TY < Y0 + 2 then TY := Y0 + 2;
          Say(C, TX, TY, Format('%d', [I + 1]), 9, CRed, True);
        end;
    end;

  Say(C, X0, 6, Format('640 × 420 px ／ %.1f mm 宽 ／ %.0f 灰阶铺开的平针布',
    [HoW * HoMMPerPx, FScene.MeanYarn]), 8, CMuted);
  Say(C, X0 + SW - 190, 6, Format('大洞 %d ／ 编织孔 %d',
    [FScene.BigCount, FScene.SmallCount]), 8, CInk, True);
end;

{ ------------------------------------------------------- the table and bars }

procedure THoleForm324.DrawTable(const C: TCanvas; const W, H: Integer);
var
  I, LeftW, RowH, RowY, X, BW, BH, Base, MaxC, Lv, Cnt, Big, Gap, BWid: Integer;
  R: THoleRec;
begin
  Box(C, 0, 0, W, H, CCard);

  LeftW := W * 58 div 100;
  if LeftW < 380 then LeftW := 380;
  RowH := 22;

  Say(C, 14, 6, '孔 表（按面积从大到小）', 9, CInk, True);
  Seg(C, 12, 24, LeftW - 12, 24, CRule);
  Say(C, 16, 28, '#', 8, CMuted);
  Say(C, 44, 28, '当量径 px', 8, CMuted);
  SayNum(C, 190, 28, 'mm', 8, CMuted);
  SayNum(C, 268, 28, '面积 px', 8, CMuted);
  SayNum(C, LeftW - 16, 28, '判', 8, CMuted);
  Seg(C, 12, 44, LeftW - 12, 44, CRule);

  RowY := 48;
  for I := 0 to FScene.Count - 1 do
    begin
      if RowY + RowH > H - 4 then Break;
      R := FScene.Hole(I);
      if Odd(I) then Box(C, 12, RowY - 2, LeftW - 12, RowY + RowH - 4,
        C_(248, 246, 242));
      Say(C, 16, RowY, Format('%d', [I + 1]), 9, CInk, R.Big);
      Say(C, 44, RowY, FormatFloat('0.0', R.EqDia), 9, CInk);
      SayNum(C, 190, RowY, FormatFloat('0.00', R.Equiv), 9,
        Pick(R.Big, CRed, CMuted));
      SayNum(C, 268, RowY, IntToStr(R.Area), 9, CInk);
      if R.Big then SayNum(C, LeftW - 16, RowY, '洞', 9, CRed)
      else SayNum(C, LeftW - 16, RowY, '孔', 9, CAmber);
      RowY := RowY + RowH;
    end;

  if RowY = 48 then Say(C, 16, 52, '这个阈值下一处暗区都没有', 9, CMuted);

  { the sweep: three cuts side by side }
  X := LeftW + 4;
  Seg(C, X - 12, 8, X - 12, H - 8, CRule);
  Say(C, X, 6, '三 档 阈 值', 9, CInk, True);

  MaxC := 1;
  for Lv := 0 to HoLevels - 1 do
    if FScene.CountAt(Lv) > MaxC then MaxC := FScene.CountAt(Lv);

  BWid := (W - X - 16) div HoLevels;
  Gap := 6;
  Base := H - 34;
  if Base < 60 then Base := 60;

  for Lv := 0 to HoLevels - 1 do
    begin
      Cnt := FScene.CountAt(Lv);
      Big := FScene.BigAt(Lv);
      BW := BWid - Gap * 2;
      BH := Round((Base - 64) * Cnt / MaxC);
      if BH < 4 then BH := 4;

      Box(C, X + Lv * BWid + Gap, Base - BH, X + Lv * BWid + Gap + BW,
        Base, Pick(Lv = FScene.Level, CBlue, C_(206, 210, 216)));
      if Lv = FScene.Level then
        begin
          C.Brush.Style := bsClear;
          C.Pen.Color := CBlue;
          C.Pen.Width := 2;
          C.Rectangle(X + Lv * BWid + Gap - 2, Base - BH - 2,
            X + Lv * BWid + Gap + BW + 2, Base + 2);
          C.Pen.Width := 1;
        end;

      SayNum(C, X + Lv * BWid + Gap + BW, Base - BH - 18,
        Format('%d', [Cnt]), 11, CInk, True);
      Say(C, X + Lv * BWid + Gap, Base + 4,
        FScene.LevelName(Lv), 8, CInk, Lv = FScene.Level);
      Say(C, X + Lv * BWid + Gap, Base + 18,
        Format('大洞 %d', [Big]), 8, Pick(Big > 0, CRed, CMuted));
    end;

  Say(C, X, H - 14, '阈值越松（数字越大），暗区越容易被算成洞：'
    + '四处在一条纬线上的编织孔会顺着毛边连成一片。', 7, CMuted);
end;

procedure THoleForm324.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure THoleForm324.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPanel(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure THoleForm324.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawTable(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure THoleForm324.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FScene.SetLevel(ComboPick.ItemIndex);
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  UpdateStatus('换了一档阈值，孔表跟着重算');
end;

procedure THoleForm324.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
  R: THoleRec;
  FileName: string;
begin
  FileName := DemoOutFile('holes', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('id,cx,cy,area,bw,bh,eq_dia_px,eq_dia_mm,big');
    for I := 0 to FScene.Count - 1 do
      begin
        R := FScene.Hole(I);
        Lines.Add(Format('%d,%d,%d,%d,%d,%d,%.2f,%.2f,%d',
          [I + 1, R.CX, R.CY, R.Area, R.BW, R.BH, R.EqDia, R.Equiv,
           Ord(R.Big)]));
      end;
    Lines.Add(Format('# cut=%d level=%s holes=%d big=%d verdict=%s',
      [FScene.CutOf(FScene.Level), FScene.LevelName(FScene.Level),
       FScene.Count, FScene.BigCount, FScene.Verdict]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure THoleForm324.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 324 ／ 针织物·破洞检出与判定' + sLineBreak + sLineBreak
    + Format('这一幅 640×420、0.15 mm/px 的近景里，标准阈值 %d 灰阶下'
      + '检出 %d 处暗区，其中 %d 处当量直径过了 45 px。',
      [FScene.CutOf(1), FScene.CountAt(1), FScene.BigAt(1)])
    + sLineBreak + sLineBreak
    + '为什么不能只看"暗"：针织的线圈之间本来就是暗缝，'
    + '阈值往下压两格，整幅布都能变成"洞"；'
    + '所以判据是面积——24 px 以下当织机灰尘扔掉，'
    + '45 px 当量直径以上才算真破洞。' + sLineBreak + sLineBreak
    + '为什么阈值不能随便放松：横向排着四个编织孔，'
    + '中间有一段被磨毛的纱（124 灰阶），'
    + '松到 128 就把这段毛边一起吞下去，四个孔连成一个"大洞"，'
    + '当量直径 52 px，凭空多出一处 C 等。' + sLineBreak + sLineBreak
    + '钱的账：一匹布 12 个视场，机器 4.8 元一匹，'
    + '人工验布 2.6 元一匹再乘上漏检返工，'
    + '拒收判断早一步，省的是后面裁片和缝制的工。');
end;

procedure THoleForm324.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function THoleForm324.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the table card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel (622x640 at the default window). }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(620, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(300, PaintCheck.ClientHeight);
    DrawTable(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function THoleForm324.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function THoleForm324.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function THoleForm324.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure THoleForm324.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
