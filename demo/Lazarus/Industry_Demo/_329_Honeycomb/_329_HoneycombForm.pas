unit _329_HoneycombForm;

{

  Window for demo 329 - honeycomb core edge (LCL).

  Ported from S:\Industry_Demo\_329_Honeycomb\_329_HoneycombForm.pas.

  A 800x130 strip is three thin layers, so the picture goes across the top of
  the left card and each layer gets its own scan line drawn underneath it as a
  barcode of runs: dark block = opening, gap = wall.  The right card is a spec
  table, three rows, and the row that fails is tinted - the table is the
  finding, not a caption for the picture.

      header
      KPI strip (cells / open share / thinnest wall / verdict)
      +--------------------------------+----------------------+
      | strip + three run barcodes      | spec table 3 rows    |
      |                                 | sweep + conclusion   |
      +--------------------------------+----------------------+

  Port notes:
    * the strip is 800x130 grey bytes; they go into a pf32bit bitmap through a
      TLazIntfImage in B,G,R,A order, because LCL has no TRGBTriple;
    * the .dfm's single-item picker is filled in FormCreate but its index is set
      in FormShow behind FSilent (defect #19);
    * the local `BH` of the source is unused and stays out of the port.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _329_HoneycombScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  THcPx = packed record B, G, R, A: Byte; end;
  THcRow = array[0..HcW - 1] of THcPx;
  PHcRow = ^THcRow;

  THoneycombForm = class(TForm)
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
    FScene: THoneycombScene;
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
    procedure DrawStrip(const C: TCanvas; const W, H: Integer);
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
  HoneycombForm329: THoneycombForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_329_Honeycomb';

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

function VerdictBack(const AIdx: Integer): TColor;
begin
  case AIdx of
    0: Result := C_(236, 244, 238);
    1: Result := C_(250, 246, 231);
  else
    Result := C_(251, 235, 232);
  end;
end;

{ The strip: 800x130 grey bytes become a bitmap through an intf image. }
procedure FillHc(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PHcRow;
  XX, YY, VV: Integer;
  Q: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> HcW) or (ABmp.Height <> HcH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(HcW, HcH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Q := ASrc;
    for YY := 0 to HcH - 1 do
      begin
        Row := PHcRow(Img.GetDataLineStart(YY));
        for XX := 0 to HcW - 1 do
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

procedure THoneycombForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('329 honeycomb core');
  FOutDir := DemoExeDir;

  CDesk := C_(235, 233, 226);
  CCard := C_(255, 255, 255);
  CRule := C_(213, 211, 204);
  CInk := C_(33, 32, 28);
  CMuted := C_(117, 113, 106);
  CRed := C_(170, 56, 42);
  CGreen := C_(38, 102, 68);
  CBlue := C_(44, 76, 126);
  CAmber := C_(182, 128, 36);

  FScene := THoneycombScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FBmp := TBitmap.Create;
  FBmp.PixelFormat := pf32bit;
  FBmp.SetSize(HcW, HcH);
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

  Caption := '329 蜂窝台 — 越深的那一层，壁越薄';
  LblTitle.Caption := '蜂 窝 台';
  LblSub.Caption := '329 · 纸蜂窝芯 · 三层同切一刀，槽宽和壁厚一起看，才看得出哪层先塌';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '切 口';
  LblPhotoTag.Caption := '800×130，三层芯纸横切；每条下面一根扫描线，黑块是孔、空隙是壁';
  LblCheckTitle.Caption := '三 层 对 照';
  LblCheckTag.Caption := '格数、开孔率、壁厚、判定 —— 哪一行为红，问题就在哪一层';

  LblPickCap.Caption := '规格';
  BtnExport.Caption := '导出层检单';
  BtnAbout.Caption := '关于';
  ComboPick.Items.Clear;
  ComboPick.Items.Add('壁厚 ≥ 5.0 px（现行）');
end;

procedure THoneycombForm.FormDestroy(Sender: TObject);
begin
  FBmp.Free;
  FScene.Free;
end;

procedure THoneycombForm.BuildBitmap;
begin
  FillHc(FBmp, FScene.ImagePtr);
end;

procedure THoneycombForm.FormShow(Sender: TObject);
begin
  { The single spec entry is selected here and not in FormCreate (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 0;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('先按现行壁厚规格判一次');
end;

procedure THoneycombForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure THoneycombForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure THoneycombForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，切口按新宽度重铺');
  FReady := True;
end;

procedure THoneycombForm.Layout;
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
  CardPhoto.Width := W * 58 div 100;
  if CardPhoto.Width < 540 then CardPhoto.Width := 540;
  if CardPhoto.Width > W - 340 then CardPhoto.Width := W - 340;
  if CardPhoto.Width < 340 then CardPhoto.Width := 340;
end;

procedure THoneycombForm.UpdateKpi;
var
  R: THcRec;
begin
  R := FScene.Rec;
  Cap1.Caption := '开孔总数';
  Val1.Caption := IntToStr(R.TotalCells) + ' 格';
  Det1.Caption := Format('%d / %d / %d 层内',
    [R.Bands[0].Cells, R.Bands[1].Cells, R.Bands[2].Cells]);

  Cap2.Caption := '开孔率';
  Val2.Caption := FormatFloat('0.0', R.OpenShare * 100) + '%';
  Det2.Caption := '平均孔宽 ' + FormatFloat('0.0', R.MeanOpen) + ' px';

  Cap3.Caption := '最薄壁';
  Val3.Caption := FormatFloat('0.0', R.Bands[R.WorstIdx].MeanWall) + ' px';
  Det3.Caption := '在第 ' + IntToStr(R.WorstIdx + 1) + ' 层，规格 5.0 px';

  Cap4.Caption := '判定';
  Val4.Caption := IntToStr(R.WorstIdx + 1) + ' 层不过';
  Det4.Caption := R.Verdict;
end;

procedure THoneycombForm.UpdateStatus(const ANote: string);
var
  R: THcRec;
begin
  R := FScene.Rec;
  LblStatus.Caption := Format('三层格数 %d/%d/%d ／ 开孔率 %.1f%% ／ 壁厚 '
    + '%.1f/%.1f/%.1f px ／ 阈 %.1f ｜ %s —— %s',
    [R.Bands[0].Cells, R.Bands[1].Cells, R.Bands[2].Cells, R.OpenShare * 100,
     R.Bands[0].MeanWall, R.Bands[1].MeanWall, R.Bands[2].MeanWall,
     R.Threshold, R.Verdict, ANote]);
end;

{ -------------------------------------------------------------- the strip }

procedure THoneycombForm.DrawStrip(const C: TCanvas; const W, H: Integer);
var
  SW, SH, X0, Y0, I, Bw, X, BarY, BarH, Vis: Integer;
  Sc: Double;
  R: THcRec;
  Band: THcBand;
begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Rec;

  SW := W - 28;
  SH := Round(SW * HcH / HcW);
  if SH > H * 40 div 100 then
    begin
      SH := H * 40 div 100;
      SW := Round(SH * HcW / HcH);
    end;
  if SW < 100 then Exit;
  X0 := 14;
  Y0 := 26;
  C.StretchDraw(Rect(X0, Y0, X0 + SW, Y0 + SH), FBmp);
  C.Brush.Style := bsClear;
  C.Pen.Color := CRule;
  C.Rectangle(X0 - 1, Y0 - 1, X0 + SW + 1, Y0 + SH + 1);

  Sc := SW / HcW;
  Say(C, X0, 6, '芯纸切口（外侧两层完整，第三层壁已经压薄）', 8, CMuted);

  { three scan-line barcodes, one under the other, each scaled to the strip
    width so a run lines up under the opening it came from }
  BarY := Y0 + SH + 30;
  BarH := (H - BarY - 26) div 3 - 12;
  if BarH < 8 then BarH := 8;
  Vis := W - 28;
  for I := 0 to HcBands - 1 do
    begin
      Band := R.Bands[I];
      Seg(C, X0, BarY - 4, X0 + Vis, BarY - 4, CRule);
      Say(C, X0, BarY - 20, Format('第 %d 层 · %d 格 · 壁 %.1f px · 开孔 %.1f%%',
        [I + 1, Band.Cells, Band.MeanWall, Band.OpenShare * 100]), 8,
        VerdictColor(Band.VerdictIdx), True);

      { a bar per opening, width in proportion, so the count is countable }
      Bw := (Vis - Band.Cells * 2) div Math.Max(1, Band.Cells);
      if Bw < 2 then Bw := 2;
      X := X0;
      while X + Bw <= X0 + Vis do
        begin
          Box(C, X, BarY, X + Bw, BarY + BarH,
            Pick(Band.VerdictIdx = 2, C_(200, 96, 80), CBlue));
          Inc(X, Bw + 2);
        end;
      SayNum(C, X0 + Vis, BarY + BarH - 12,
        IntToStr(Band.Cells) + ' 格', 8, VerdictColor(Band.VerdictIdx), True);
      Inc(BarY, BarH + 20);
    end;

  Say(C, X0, H - 18, '一个方块 = 一个孔；方块之间的缝就是壁。缝越细，压起来越先塌。',
    8, CMuted);
end;

{ -------------------------------------------------------------- the table }

procedure THoneycombForm.DrawTable(const C: TCanvas; const W, H: Integer);
var
  R: THcRec;
  I, Y, RowH, X1, X2, X3, X4: Integer;
  Band: THcBand;
  ColW: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  R := FScene.Rec;

  Say(C, 16, 10, '三 层 对 照', 9, CInk, True);
  Seg(C, 14, 28, W - 14, 28, CRule);

  ColW := (W - 32) div 4;
  X1 := 16;
  X2 := X1 + ColW;
  X3 := X2 + ColW;
  X4 := X3 + ColW;

  Y := 34;
  Say(C, X1, Y, '层', 8, CMuted);
  Say(C, X2, Y, '格数', 8, CMuted);
  Say(C, X3, Y, '开孔率', 8, CMuted);
  Say(C, X4, Y, '壁厚', 8, CMuted);
  Y := Y + 16;

  RowH := 34;
  for I := 0 to HcBands - 1 do
    begin
      Band := R.Bands[I];
      Box(C, 12, Y, W - 12, Y + RowH, VerdictBack(Band.VerdictIdx));
      Say(C, X1 + 4, Y + 9, '第 ' + IntToStr(I + 1) + ' 层', 10,
        VerdictColor(Band.VerdictIdx), True);
      SayNum(C, X2 + ColW - 8, Y + 10, IntToStr(Band.Cells), 10, CInk);
      SayNum(C, X3 + ColW - 8, Y + 10,
        FormatFloat('0.0', Band.OpenShare * 100) + '%', 10, CInk);
      SayNum(C, X4 + ColW - 8, Y + 8,
        FormatFloat('0.0', Band.MeanWall), 11, VerdictColor(Band.VerdictIdx), True);
      Say(C, X1 + 4, Y + 22, Band.Verdict, 7, VerdictColor(Band.VerdictIdx));
      Y := Y + RowH + 4;
    end;

  Seg(C, 14, Y + 2, W - 14, Y + 2, CRule);
  Y := Y + 10;

  Box(C, 12, Y, W - 12, Y + 40, VerdictBack(2));
  Say(C, 22, Y + 6, R.Verdict, 11, CRed, True);
  Say(C, 22, Y + 24, Format('最薄 %.1f px，规格 %s', [R.Bands[R.WorstIdx].MeanWall,
    '5.0 px']), 8, CInk);
  Y := Y + 50;

  Say(C, 16, Y, '为 什 么 看 壁 不 看 孔', 9, CInk, True);
  Say(C, 16, Y + 18, '孔大一点，抗压按壁算；壁薄一点，纸就少了、成本低了，'
    + '但一压就屈曲。', 8, CInk);
  Say(C, 16, Y + 34, Format('这一刀的代价：第三层开孔率 %.1f%%（比第一层高 %.1f 个点），'
    + '壁只剩 %.1f px。', [R.Bands[2].OpenShare * 100,
    (R.Bands[2].OpenShare - R.Bands[0].OpenShare) * 100,
    R.Bands[2].MeanWall]), 8, CInk);
  Y := Y + 56;

  if Y + 60 > H then Exit;
  Say(C, 16, Y, '阈 值 扫 一 遍', 8, CMuted);
  Say(C, 16, Y + 14, Format('孔数在 %.0f…%.0f 灰之间只在 %d~%d 格浮动，说明数出来的'
    + '是孔，不是我挑的数。', [FScene.SweepT(0), FScene.SweepT(HcSweepN - 1),
    FScene.SweepC(0), FScene.SweepC(HcSweepN - 1)]), 8, CMuted);
end;

procedure THoneycombForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure THoneycombForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawStrip(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure THoneycombForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawTable(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ------------------------------------------------------------------ actions }

procedure THoneycombForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  PaintCheck.Invalidate;
  UpdateStatus('规格是写死的 5.0 px，只用来对照，不改数');
end;

procedure THoneycombForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  R: THcRec;
  I: Integer;
  FileName: string;
begin
  FileName := DemoOutFile('core_layers', '.csv');
  R := FScene.Rec;
  Lines := TStringList.Create;
  try
    Lines.Add('layer,cells,mean_open_px,mean_wall_px,min_wall_px,'
      + 'open_share,edge_px,threshold,verdict');
    for I := 0 to HcBands - 1 do
      Lines.Add(Format('%d,%d,%.2f,%.2f,%.2f,%.4f,%.2f,%.1f,%s',
        [I + 1, R.Bands[I].Cells, R.Bands[I].MeanOpen, R.Bands[I].MeanWall,
         R.Bands[I].MinWall, R.Bands[I].OpenShare, R.Bands[I].Edge,
         R.Threshold, R.Bands[I].Verdict]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure THoneycombForm.BtnAboutClick(Sender: TObject);
var
  R: THcRec;
begin
  R := FScene.Rec;
  ShowMessage('演示 329 ／ 纸蜂窝芯·三层切口层检' + sLineBreak + sLineBreak
    + Format('三层 %d 格：开孔率 %.1f%%，平均孔宽 %.1f px，最薄壁 %.1f px'
      + '（第 %d 层）。', [R.TotalCells, R.OpenShare * 100, R.MeanOpen,
      R.Bands[R.WorstIdx].MeanWall, R.WorstIdx + 1])
    + sLineBreak + sLineBreak
    + '量法只有一条线：在每层中间横着扫一遍，暗的一段是孔、亮的一段是壁，'
    + '数出孔数、量出孔宽和壁宽。孔宽除以 √3 是六边形对边距，'
    + '所以"格边"这个数是从孔宽推出来的，不是另量的。'
    + sLineBreak + sLineBreak
    + '这里一个毫米都不写：切口里没有比例尺，写上去就是编的。'
    + '能站得住的只有比值——格数、开孔率、壁厚，以及由它们决定的判定。'
    + sLineBreak + sLineBreak
    + '第三层是故意做薄的：开孔更宽、壁只剩 3 px 出头，'
    + '纸省了，抗压却在这一层先屈曲，所以整板判退。');
end;

procedure THoneycombForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function THoneycombForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the layer table at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(400, PaintCheck.ClientHeight);
    DrawTable(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function THoneycombForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function THoneycombForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function THoneycombForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure THoneycombForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
