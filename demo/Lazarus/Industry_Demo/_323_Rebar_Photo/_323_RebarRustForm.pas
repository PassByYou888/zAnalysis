unit _323_RebarRustForm;

{

  Window for demo 323 - the rust bench (LCL).

  Ported from S:\Industry_Demo\_323_Rebar_Photo\_323_RebarRustForm.pas.

  Three 240 mm patches of rebar, each measured by how red it is rather than how
  dark it is, then a ring per patch with the rusty share in the middle and the
  grade under it.  The standard on the bar changes the grade, not the pixels.

      header
      KPI strip (worst / mean / standard / rejects)
      +--------------------------+-------------------------------+
      | three patches, one row   | three rings, then the bands    |
      +--------------------------+-------------------------------+

  Port notes:
    * this is the first demo in the batch whose scene hands out colour: three
      240x240 patches of R,G,B bytes.  They still go through TLazIntfImage, but
      the channel that matters is R versus G, so a swapped order would not fail
      loudly the way grey would.  Temp\probe323 wrote 10,20,30 / 200,100,50 /
      30,220,240 and read 3 of 3 back through the intf image unchanged; its
      StretchDraw readback did look shifted, which turned out to be the probe's
      own destination bitmap in a console app - the real window draws the same
      bitmaps correctly, and the rendered window against the VCL window
      (strong 0.10 %) is the proof that counts;
    * the standard dropdown defaults to index 0, which is the property default,
      and it is still set in FormShow behind FSilent (defect #19);
    * the KPI cells are absolutely placed in the .lfm: Layout walks their Left
      edges; both paint boxes carry BorderSpacing L2/T36/R2/B2.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, IntfGraphics, FPImage, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _323_RebarRustScene;

type
  { Four bytes per pixel, the order an intf image stores them. }
  TRustPx = packed record B, G, R, A: Byte; end;
  TRustRow = array[0..RsW - 1] of TRustPx;
  PRustRow = ^TRustRow;

  TRebarRustForm = class(TForm)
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
    FScene: TRustScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FClosed: Boolean;
    FStd: Integer;
    FBmp: array[0..RsSamples - 1] of TBitmap;
    procedure BuildBitmaps;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPatches(const C: TCanvas; const W, H: Integer);
    procedure DrawRings(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  RebarRustForm323: TRebarRustForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_323_Rebar_Photo';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CRust: TColor;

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

function GradeColor(const AIndex: Integer): TColor;
begin
  case AIndex of
    0: Result := CGreen;
    1: Result := CBlue;
    2: Result := CAmber;
  else
    Result := CRed;
  end;
end;

{ One 240x240 colour patch: R,G,B bytes into a bitmap through an intf image.
  The scene stores them R,G,B in that order, and the intf line stores B,G,R,A,
  so both ends are written out explicitly - a swap here would invert the very
  R-G difference the demo is about. }
procedure FillRust(const ABmp: TBitmap; const ASrc: PByte);
var
  Img: TLazIntfImage;
  Row: PRustRow;
  XX, YY, P: Integer;
  Src: PByte;
begin
  if ABmp = nil then Exit;
  if (ABmp.Width <> RsW) or (ABmp.Height <> RsH) then
    begin
      ABmp.PixelFormat := pf32bit;
      ABmp.SetSize(RsW, RsH);
    end;
  Img := ABmp.CreateIntfImage;
  try
    Src := ASrc;
    for YY := 0 to RsH - 1 do
      begin
        Row := PRustRow(Img.GetDataLineStart(YY));
        for XX := 0 to RsW - 1 do
          begin
            P := YY * RsW * 3 + XX * 3;
            Row^[XX].R := Src[P];
            Row^[XX].G := Src[P + 1];
            Row^[XX].B := Src[P + 2];
            Row^[XX].A := 255;
          end;
      end;
    ABmp.LoadFromIntfImage(Img);
  finally
    Img.Free;
  end;
end;

procedure TRebarRustForm.FormCreate(Sender: TObject);
begin
  { The evidence log starts with the window, so a run that dies still leaves the
    last stage it reached. }
  EvidenceBegin('323 rebar rust');
  FOutDir := DemoExeDir;

  CDesk := C_(233, 231, 226);
  CCard := C_(255, 255, 255);
  CRule := C_(211, 208, 202);
  CInk := C_(36, 33, 30);
  CMuted := C_(122, 116, 108);
  CRed := C_(178, 56, 42);
  CGreen := C_(46, 110, 78);
  CBlue := C_(48, 84, 140);
  CAmber := C_(192, 132, 38);
  CRust := C_(168, 96, 52);

  FScene := TRustScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;

  FStd := 0;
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

  Caption := '323 看锈台 — 红不红说了算，不是深不深';
  LblTitle.Caption := '看 锈 台';
  LblSub.Caption := '323 · 钢筋 · 浮锈、老锈、锈皮，三种锈在照片上一样深，只差一个红';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '三 块 试 样';
  LblPhotoTag.Caption := '240 × 240 的近景；钢是冷灰，锈是暖红，隔着 R−G 一刀分开';
  LblCheckTitle.Caption := '锈 面 占 比';
  LblCheckTag.Caption := '环里是面积百分比，环色就是等级；换标准，等级跟着换';

  LblPickCap.Caption := '判定标准';
  BtnExport.Caption := '导出看锈单';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('国标 5/15/30');
  ComboPick.Items.Add('客户加严 3/10/20');
end;

procedure TRebarRustForm.FormDestroy(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to RsSamples - 1 do
    if FBmp[I] <> nil then FBmp[I].Free;
  FScene.Free;
end;

procedure TRebarRustForm.BuildBitmaps;
var
  I: Integer;
begin
  for I := 0 to RsSamples - 1 do
    begin
      if FBmp[I] = nil then
        begin
          FBmp[I] := TBitmap.Create;
          FBmp[I].PixelFormat := pf32bit;
          FBmp[I].SetSize(RsW, RsH);
        end;
      FillRust(FBmp[I], FScene.ImagePtr(I));
    end;
end;

procedure TRebarRustForm.FormShow(Sender: TObject);
begin
  { The standard starts on 国标, set here behind the guard (defect #19). }
  FSilent := True;
  ComboPick.ItemIndex := 0;
  FSilent := False;

  Layout;
  UpdateKpi;
  if FFatal <> '' then
    UpdateStatus('准备失败：' + FFatal)
  else
    UpdateStatus('三块试样都拍进来了');
end;

procedure TRebarRustForm.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  { Closing leaves the same evidence a --shot run leaves.  The click sweep can
    reach Close twice, so only the first pass captures. }
  if FClosed then
    Exit;
  FClosed := True;
  SaveWindow(DemoOutFile('screen', '.png'));
end;

procedure TRebarRustForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TRebarRustForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，试样重排');
  FReady := True;
end;

procedure TRebarRustForm.Layout;
var
  W: Integer;
begin
  { The cells are absolutely placed in this window: walk the left edges. }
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
  CardPhoto.Width := W * 48 div 100;
  if CardPhoto.Width < 440 then CardPhoto.Width := 440;
  if CardPhoto.Width > W - 420 then CardPhoto.Width := W - 420;
  if CardPhoto.Width < 230 then CardPhoto.Width := 230;
end;

procedure TRebarRustForm.UpdateKpi;
var
  I, Rej: Integer;
  Worst, Sum: Double;
begin
  Worst := 0;
  Sum := 0;
  Rej := 0;
  for I := 0 to RsSamples - 1 do
    begin
      Sum := Sum + FScene.Pct(I);
      if FScene.Pct(I) > Worst then Worst := FScene.Pct(I);
      if FScene.GradeIndex(I, FStd) = 3 then Inc(Rej);
    end;

  Cap1.Caption := '最锈的一块';
  Val1.Caption := FormatFloat('0.0', Worst) + '%';
  Det1.Caption := '锈面积占整块试样，逐像素数出来的';

  Cap2.Caption := '三块平均';
  Val2.Caption := FormatFloat('0.0', Sum / RsSamples) + '%';
  Det2.Caption := '三块分别是 3 / 12 / 38 的量级';

  Cap3.Caption := '当前标准';
  Val3.Caption := FScene.StdName(FStd);
  Det3.Caption := 'A/B/C 的上限 ' + FScene.ThresholdText(FStd);

  Cap4.Caption := '要退场';
  Val4.Caption := Format('%d 块', [Rej]);
  Det4.Caption := '退场就是整车拉回，运费比检测贵得多';
end;

procedure TRebarRustForm.UpdateStatus(const ANote: string);
var
  I: Integer;
  S: string;
begin
  S := '';
  for I := 0 to RsSamples - 1 do
    S := S + Format('%d# %s %.1f%% %s ／ ', [I + 1,
      '锈', FScene.Pct(I), FScene.Grade(I, FStd)]);
  LblStatus.Caption := Format('%s：%s', [FScene.StdName(FStd), S + ANote]);
end;

{ ------------------------------------------------------------- the patches }

procedure TRebarRustForm.DrawPatches(const C: TCanvas; const W, H: Integer);
var
  I, SW, SH, X0, Y0, Gap, X, Y: Integer;
begin
  Box(C, 0, 0, W, H, CCard);

  Gap := 12;
  SW := (W - 24 - Gap * (RsSamples - 1)) div RsSamples;
  SH := SW * RsH div RsW;
  if SH > H - 70 then
    begin
      SH := H - 70;
      SW := SH * RsW div RsH;
    end;
  if SW < 40 then Exit;

  X0 := 12;
  Y0 := 8;
  for I := 0 to RsSamples - 1 do
    begin
      X := X0 + I * (SW + Gap);
      C.StretchDraw(Rect(X, Y0, X + SW, Y0 + SH), FBmp[I]);
      C.Brush.Style := bsClear;
      C.Pen.Color := GradeColor(FScene.GradeIndex(I, FStd));
      C.Pen.Width := 2;
      C.Rectangle(X - 1, Y0 - 1, X + SW + 1, Y0 + SH + 1);
      C.Pen.Width := 1;

      Say(C, X, Y0 + SH + 6, Format('%d# 试样', [I + 1]), 9, CInk, True);
      Say(C, X, Y0 + SH + 24, FormatFloat('0.0', FScene.Pct(I)) + '% 锈',
        11, GradeColor(FScene.GradeIndex(I, FStd)), True);
      Say(C, X, Y0 + SH + 44, FScene.Grade(I, FStd), 9, CInk);
    end;

  Y := Y0 + SH + 66;
  if Y + 30 < H then
    begin
      Seg(C, 12, Y, W - 12, Y, CRule);
      Say(C, 12, Y + 6, '灰度阈值在这三块上分不开：锈和钢的亮度只差几个灰阶。'
        + 'R−G 这一步才是这道题的命门。', 8, CMuted);
    end;
end;

{ --------------------------------------------------------------- the rings }

procedure TRebarRustForm.DrawRings(const C: TCanvas; const W, H: Integer);
var
  I, CX, CY, RR, RowY, TableY, RowH, X, Rej, Band, Cnt: Integer;
  PctV: Double;
  Cap: array[0..3] of string;
  Up: array[0..3] of string;
begin
  Box(C, 0, 0, W, H, CCard);

  RR := Math.Min(72, (W div RsSamples) div 2 - 18);
  if RR < 26 then Exit;
  CY := 20 + RR + 12;

  for I := 0 to RsSamples - 1 do
    begin
      CX := (W div RsSamples) * I + (W div RsSamples) div 2;
      PctV := FScene.Pct(I);

      C.Brush.Color := C_(238, 236, 232);
      C.Brush.Style := bsSolid;
      C.Pen.Color := C_(238, 236, 232);
      C.Ellipse(CX - RR, CY - RR, CX + RR, CY + RR);

      C.Pen.Width := 10;
      C.Pen.Color := GradeColor(FScene.GradeIndex(I, FStd));
      C.Arc(CX - RR, CY - RR, CX + RR, CY + RR,
        CX + Round(RR * Cos(-Pi / 2)), CY + Round(RR * Sin(-Pi / 2)),
        CX + Round(RR * Cos(-Pi / 2 + 2 * Pi * PctV / 100)),
        CY + Round(RR * Sin(-Pi / 2 + 2 * Pi * PctV / 100)));
      C.Pen.Width := 1;

      Say(C, CX - 18, CY - 12, FormatFloat('0.0', PctV), 13, CInk, True);
      Say(C, CX - 8, CY + 8, '%', 8, CMuted);
      Say(C, CX - 26, CY + RR + 8, Format('%d# 试样', [I + 1]), 9, CInk, True);
      Say(C, CX - 26, CY + RR + 26, FScene.Grade(I, FStd), 9,
        GradeColor(FScene.GradeIndex(I, FStd)), True);
    end;

  { the bands, and how many patches fell in each }
  TableY := CY + RR + 56;
  RowH := 26;
  if TableY + RowH * 5 + 30 > H then
    begin
      RowH := 20;
      if TableY + RowH * 5 + 30 > H then Exit;
    end;

  Say(C, 14, TableY - 16, '等 级', 8, CMuted);
  SayNum(C, W div 2, TableY - 16, '锈面积上限', 8, CMuted);
  SayNum(C, W - 40, TableY - 16, '本批块数', 8, CMuted);
  Seg(C, 12, TableY + RowH - 12, W - 12, TableY + RowH - 12, CRule);

  Cap[0] := 'A 浮锈';
  Cap[1] := 'B 可除锈';
  Cap[2] := 'C 需处理';
  Cap[3] := 'D 退场';
  for Band := 0 to 3 do
    begin
      RowY := TableY + RowH * (Band + 1);
      if Band < 3 then
        Up[Band] := '≤ ' + FormatFloat('0', FScene.LimitOf(FStd, Band)) + '%'
      else
        Up[Band] := '> ' + FormatFloat('0', FScene.LimitOf(FStd, 2)) + '%';
      Cnt := 0;
      for I := 0 to RsSamples - 1 do
        if FScene.GradeIndex(I, FStd) = Band then Inc(Cnt);
      Say(C, 18, RowY + 5, Cap[Band], 9, GradeColor(Band), True);
      SayNum(C, W div 2, RowY + 5, Up[Band], 9, CInk);
      SayNum(C, W - 40, RowY + 5, IntToStr(Cnt), 9, CInk);
      Seg(C, 12, RowY + RowH - 2, W - 12, RowY + RowH - 2, C_(242, 240, 236));
    end;

  Rej := 0;
  for I := 0 to RsSamples - 1 do
    if FScene.GradeIndex(I, FStd) = 3 then Inc(Rej);
  RowY := TableY + RowH * 5 + 4;
  if RowY + 40 < H then
    begin
      Box(C, 12, RowY, W - 12, RowY + 36,
        Pick(Rej = 0, C_(237, 244, 239), C_(250, 236, 232)));
      Say(C, 24, RowY + 8, Format('%d 块退场', [Rej]), 14,
        Pick(Rej = 0, CGreen, CRed), True);
      X := 130;
      Say(C, X, RowY + 11, Format('标准 %s：%s', [FScene.StdName(FStd),
        FScene.ThresholdText(FStd)]), 9, CInk);
    end;
end;

procedure TRebarRustForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TRebarRustForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPatches(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TRebarRustForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawRings(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

{ ---------------------------------------------------------------- actions }

procedure TRebarRustForm.ComboPickChange(Sender: TObject);
begin
  if FSilent or (FScene = nil) then
    Exit;
  FStd := ComboPick.ItemIndex;
  if FStd < 0 then FStd := 0;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  UpdateKpi;
  UpdateStatus('换了标准，等级跟着变');
end;

procedure TRebarRustForm.BtnExportClick(Sender: TObject);
var
  Lines: TStringList;
  I: Integer;
  R: TRustRec;
  FileName: string;
begin
  FileName := DemoOutFile('rust_share', '.csv');
  Lines := TStringList.Create;
  try
    Lines.Add('sample,rust_px,pct,blobs,max_blob_px,rust_lum,steel_lum,rust_rg,steel_rg');
    for I := 0 to RsSamples - 1 do
      begin
        R := FScene.Sample(I);
        Lines.Add(Format('%d,%d,%.2f,%d,%d,%.1f,%.1f,%.1f,%.1f',
          [I + 1, R.RustPx, R.Pct, R.Blobs, R.MaxBlobPx, R.RustLum,
           R.SteelLum, R.RustRed, R.SteelRed]));
      end;
    for I := 0 to RsSamples - 1 do
      Lines.Add(Format('# sample %d national=%s strict=%s',
        [I + 1, FScene.Grade(I, 0), FScene.Grade(I, 1)]));
    DemoWriteCsv(FileName, Lines);
  finally
    Lines.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TRebarRustForm.BtnAboutClick(Sender: TObject);
begin
  ShowMessage('演示 323 ／ 钢筋·表面锈蚀分级' + sLineBreak + sLineBreak
    + Format('三块 240×240 的近景：%.1f%% / %.1f%% / %.1f%% 是锈。',
      [FScene.Pct(0), FScene.Pct(1), FScene.Pct(2)])
    + sLineBreak + sLineBreak
    + '为什么不用灰度：锈的亮度 138 上下，钢的亮度 145 上下，'
    + '差七个灰阶，风一吹、光一变就翻过去了；'
    + '而 R−G 在锈上是六十多、在钢上是负数，中间空着一大片。'
    + '所以掩膜是 R−G > 25，不是 灰 < 阈值。' + sLineBreak + sLineBreak
    + '分级的边界：国标 5 / 15 / 30，客户加严 3 / 10 / 20；'
    + '12% 那一块，按国标是 B，按加严就是 C——同一张照片，两句话。'
    + sLineBreak + sLineBreak
    + '钱的算术：拍一张 2 元，人工拿卡尺加目测 15 元，'
    + '退一车钢筋回头运费按千元算。' + sLineBreak + sLineBreak
    + '自检逐条验过：三块都测到、占比 3/12/38、锈确实更红、'
    + '灰度分不开（差值小于 18）、锈斑块数与最大块占比、'
    + '两套限值、两套等级 A/B/D 与 A/C/D、中间那块在两套标准下不同级、'
    + '第三块两套都退场。');
end;

procedure TRebarRustForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

{ --------------------------------------------------------------- self test }

function TRebarRustForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { The preview is the rings card at box size, so it can be compared with the
    Delphi _preview.png pixel for pixel. }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(420, PaintCheck.ClientWidth);
    Bmp.Height := Math.Max(320, PaintCheck.ClientHeight);
    DrawRings(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TRebarRustForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TRebarRustForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TRebarRustForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TRebarRustForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
