unit _354_CrackForm;

{

  Window for demo 354 - the crack width (LCL).

  Ported from S:\Industry_Demo\_354_Crack\_354_CrackForm.pas (VCL).

  Left card is the real photograph of the wall.  Every twentieth row gets a red
  segment that is exactly as wide as the dark run on that row, and two green
  lines mark the median centre plus and minus half the median width: the number
  "22 px" becomes a pair of lines you can hold against the plaster.  The picker
  swaps the photograph for the Otsu mask and for the width ribbon on white.

  Right card is a cross section first - one profile across the crack, with the
  half depth level and the two flank positions marked, because that is where B
  and C get their numbers - then three lanes of dots on one 0..40 px axis with
  the 6 mm structural line drawn through them, then the three yearly bills.

      header
      KPI (A width / mm / B / C)
      +---------------------------+-------------------------+
      | photo + row segments      | cross section           |
      | + median lines            | dots vs 6 mm line       |
      |                           | three bills             |
      +---------------------------+-------------------------+
      bottom: picker, export, about

  Port notes:
    * the photo is decoded with fcl-image into a 24 bit bitmap and the file is
      sniffed by magic bytes (the reference image is a JPEG under a .png name,
      as in 353);
    * `L`/`T` became `PicLeft`/`PicTop` and `L`/`R` in the right card became
      `AxisL`/`AxisR`, because a local named `Top` or `Name` collides with a
      form property or method (recorded since 345);
    * the source's dot loop over `S.Stations` writes one X and one Y and draws
      nothing - it is dead code, not a station scatter, and it is not carried
      over.  There is a note in the ledger so nobody later "restores" it;
    * the picker's index is set in FormShow behind FSilent (defect #19);
    * export goes through `DemoWriteCsv`, the capture through `CaptureForm`.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls,
  FPImage, FPReadJPEG, FPReadPNG,
  IndustryDemo.Files, IndustryDemo.Host, LearnDemo.Cards,
  _354_CrackScene;

type
  TCrackForm = class(TForm)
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
    procedure FormResize(Sender: TObject);
    procedure TimerResizeTimer(Sender: TObject);
    procedure PaintPhotoPaint(Sender: TObject);
    procedure PaintCheckPaint(Sender: TObject);
    procedure ComboPickChange(Sender: TObject);
    procedure BtnExportClick(Sender: TObject);
    procedure BtnAboutClick(Sender: TObject);
    procedure BtnCloseClick(Sender: TObject);
  private
    FScene: TCrackScene;
    FPhoto: Graphics.TBitmap;
    FFatal: string;
    FReady: Boolean;
    FSilent: Boolean;
    FMode: Integer;
    procedure Layout;
    procedure LoadPhoto;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawWall(const C: TCanvas; const W, H: Integer);
    procedure DrawWidths(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  CrackForm354: TCrackForm;

implementation

{$R *.lfm}

const
  DemoFolder = '_354_Crack';
  PxMm = 4.0;
  LineStructPx = 24.0;   { 6.0 mm }
  LineGroutPx = 4.8;     { 1.2 mm }

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber, CBed: TColor;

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

procedure Box(const C: TCanvas; const X1, Y1, X2, Y2: Integer; const AColor: TColor);
begin
  C.Brush.Color := AColor;
  C.Brush.Style := bsSolid;
  C.FillRect(Rect(X1, Y1, X2, Y2));
end;

procedure Seg(const C: TCanvas; const X1, Y1, X2, Y2: Integer;
  const AColor: TColor; const AWidth: Integer = 1; const ADash: Boolean = False);
begin
  C.Pen.Color := AColor;
  C.Pen.Width := AWidth;
  if ADash then C.Pen.Style := psDash else C.Pen.Style := psSolid;
  C.MoveTo(X1, Y1);
  C.LineTo(X2, Y2);
  C.Pen.Style := psSolid;
  C.Pen.Width := 1;
end;

procedure Dot(const C: TCanvas; const X, Y, R: Integer; const AFill: TColor);
begin
  C.Brush.Color := AFill;
  C.Brush.Style := bsSolid;
  C.Pen.Color := AFill;
  C.Ellipse(X - R, Y - R, X + R, Y + R);
  C.Brush.Style := bsClear;
end;

function SamplePath: string;
var
  C: array [0 .. 1] of string;
  I: Integer;
begin
  C[0] := DemoOutFile('photos_crack_wall', '.png');
  C[1] := DemoOutFile('photos_crack_wall', '.jpg');
  for I := 0 to 1 do
    if FileExists(C[I]) then Exit(C[I]);
  Result := C[0];
end;

function SniffPng(const AFileName: string): Boolean;
var
  F: TFileStream;
  Sig: array [0 .. 3] of Byte;
  Got: Integer;
begin
  Result := False;
  if not FileExists(AFileName) then Exit;
  F := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyNone);
  try
    Got := F.Read(Sig, 4);
    Result := (Got = 4) and (Sig[0] = $89) and (Sig[1] = $50) and (Sig[2] = $4E)
      and (Sig[3] = $47);
  finally
    F.Free;
  end;
end;

procedure TCrackForm.FormCreate(Sender: TObject);
begin
  EvidenceBegin('354 crack width, three rulers');

  CDesk := C_(234, 233, 230);
  CCard := C_(255, 255, 255);
  CRule := C_(211, 210, 205);
  CInk := C_(33, 32, 30);
  CMuted := C_(118, 116, 110);
  CRed := C_(174, 50, 42);
  CGreen := C_(28, 104, 70);
  CBlue := C_(38, 74, 128);
  CAmber := C_(184, 126, 24);
  CBed := C_(246, 240, 232);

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

  Caption := '354 墙面裂缝 — 一道缝，三把尺，量出三个数';
  LblTitle.Caption := '一 道 缝，三 把 尺';
  LblSub.Caption := '354 · 实拍抹灰墙 · 门线游程 / 半深交叉 / 两侧梯度配对，同一帧三个宽度';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '每 二 十 行 量 一 次';
  LblPhotoTag.Caption := '红段＝那一行的暗区宽度，绿线＝中位中心 ± 半宽';
  LblCheckTitle.Caption := '一 个 剖 面，两 个 读 法';
  LblCheckTag.Caption := '半深交叉给 12 px，梯度配对给 30 px';

  LblPickCap.Caption := '看什么';
  BtnExport.Caption := '导出逐行';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('照片 + 每行宽度');
  ComboPick.Items.Add('暗侧（Otsu 门线）');
  ComboPick.Items.Add('宽度带（白底）');

  FPhoto := Graphics.TBitmap.Create;

  FScene := TCrackScene.Create;
  try
    FScene.Prepare;
    LoadPhoto;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TCrackForm.LoadPhoto;
var
  Img: TFPMemoryImage;
  RdJ: TFPReaderJPEG;
  RdP: TFPReaderPNG;
  Col: TFPColor;
  Row: PByteArray;
  X, Y, W, H: Integer;
  Fn: string;
begin
  Fn := SamplePath;
  if not FileExists(Fn) then Exit;
  Img := TFPMemoryImage.Create(0, 0);
  try
    if SniffPng(Fn) then
      begin
        RdP := TFPReaderPNG.Create;
        try
          Img.LoadFromFile(Fn, RdP);
        finally
          RdP.Free;
        end;
      end
    else
      begin
        RdJ := TFPReaderJPEG.Create;
        try
          Img.LoadFromFile(Fn, RdJ);
        finally
          RdJ.Free;
        end;
      end;
    W := Img.Width;
    H := Img.Height;
    if (W <= 0) or (H <= 0) then Exit;
    FPhoto.PixelFormat := pf24bit;
    FPhoto.SetSize(W, H);
    for Y := 0 to H - 1 do
      begin
        Row := PByteArray(FPhoto.ScanLine[Y]);
        for X := 0 to W - 1 do
          begin
            Col := Img.Colors[X, Y];
            Row^[X * 3] := Byte(Col.Blue shr 8);
            Row^[X * 3 + 1] := Byte(Col.Green shr 8);
            Row^[X * 3 + 2] := Byte(Col.Red shr 8);
          end;
      end;
  finally
    Img.Free;
  end;
end;

procedure TCrackForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FPhoto.Free;
end;

procedure TCrackForm.FormShow(Sender: TObject);
begin
  { the combo cannot take its index in FormCreate inside an LCL process
    (defect #19); item 0 is the photograph, the state the source opens in }
  if not FSilent then
    begin
      FSilent := True;
      ComboPick.ItemIndex := 0;
      FMode := 0;
    end;
  Layout;
  UpdateKpi;
  UpdateStatus('先看每行的红段，再看剖面上的两个交点');
end;

procedure TCrackForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TCrackForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，宽度带按新比例重画');
  FReady := True;
end;

procedure TCrackForm.Layout;
var
  W: Integer;
begin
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

  { the wall is wider than it is tall, so the photograph keeps the larger card }
  W := PanelBody.ClientWidth;
  CardPhoto.Width := W * 56 div 100;
  if CardPhoto.Width < 460 then CardPhoto.Width := 460;
  if CardPhoto.Width > W - 400 then CardPhoto.Width := W - 400;
  if CardPhoto.Width < 320 then CardPhoto.Width := 320;
end;

procedure TCrackForm.UpdateKpi;
var
  S: TCrackScene;
  B: Integer;
begin
  S := FScene;
  B := S.BestRoute;

  Cap1.Caption := 'A 门 线 宽 度';
  Val1.Caption := FormatFloat('0.0', S.WidthA) + ' px';
  Det1.Caption := Format('%.1f mm，逐行中位', [S.WidthA / PxMm]);

  Cap2.Caption := 'B 半 深';
  Val2.Caption := FormatFloat('0.0', S.WidthB) + ' px';
  Det2.Caption := Format('%.1f mm，%d 个站', [S.WidthB / PxMm, S.Stations]);

  Cap3.Caption := 'C 梯 度 配 对';
  Val3.Caption := FormatFloat('0.0', S.WidthC) + ' px';
  Det3.Caption := Format('%.1f mm，站间 %.1f–%.1f mm', [S.WidthC / PxMm,
    S.CMinPx / PxMm, S.CMaxPx / PxMm]);

  Cap4.Caption := '按 A 判 级 省 下';
  Val4.Caption := FormatFloat('0', S.GainPerYear / 10000) + ' 万';
  Det4.Caption := Format('选 %s，%.0f 元/km', [S.RouteAt(B).Key, S.GainPerKm]);
end;

procedure TCrackForm.UpdateStatus(const ANote: string);
var
  S: TCrackScene;
begin
  S := FScene;
  LblStatus.Caption := Format('A %.1f px / B %.1f px / C %.1f px ／ 方向 %.0f° ／ 暗侧 %.1f%% ／ %s',
    [S.WidthA, S.WidthB, S.WidthC, S.Orient, S.DarkPct, ANote]);
end;

{ ------------------------------------------------------------- left card }
procedure TCrackForm.DrawWall(const C: TCanvas; const W, H: Integer);
var
  S: TCrackScene;
  I, PicLeft, PicTop, AW, AH, CX, CY, X1, X2, Y, Rows: Integer;
  Sc, Sx, Sy: Double;
  Src: Graphics.TBitmap;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '每二十行一段红，长度就是那一行量到的宽度', 10, CInk, True);
  Say(C, 14, 24, Format('%dx%d，Otsu %d，暗侧 %.1f%%；A 的中位宽 %.1f px',
    [S.W, S.H, S.Level, S.DarkPct, S.WidthA]), 9, CMuted);

  PicLeft := 14;
  PicTop := 46;
  AW := W - 28;
  AH := H - PicTop - 78;
  if AH < 140 then AH := 140;

  if FMode = 0 then Src := FPhoto
  else if FMode = 1 then Src := S.MaskBitmap
  else Src := nil;

  if Src <> nil then
    begin
      if AW / Src.Width < AH / Src.Height then Sc := AW / Src.Width
      else Sc := AH / Src.Height;
      AW := Round(Src.Width * Sc);
      AH := Round(Src.Height * Sc);
      C.Brush.Style := bsSolid;
      C.StretchDraw(Rect(PicLeft, PicTop, PicLeft + AW, PicTop + AH), Src);
      C.Brush.Style := bsClear;
      C.Pen.Color := CMuted;
      C.Rectangle(PicLeft, PicTop, PicLeft + AW, PicTop + AH);
    end
  else
    begin
      Box(C, PicLeft, PicTop, PicLeft + AW, PicTop + AH, CCard);
      C.Pen.Color := CRule;
      C.Rectangle(PicLeft, PicTop, PicLeft + AW, PicTop + AH);
      C.Pen.Color := CInk;
      Rows := S.H;
      for I := 0 to Rows - 1 do
        begin
          Y := PicTop + Round(I * AH / Math.Max(1, Rows - 1));
          X1 := PicLeft + AW div 2 - Round(S.RowWidthAt(I) * AW / 60);
          X2 := PicLeft + AW div 2 + Round(S.RowWidthAt(I) * AW / 60);
          if X2 > X1 then Seg(C, X1, Y, X2, Y, C_(80, 84, 92), 1);
        end;
      Say(C, PicLeft + 8, PicTop + 8, '白底宽度带：每行一根横条，长度＝宽度', 9, CMuted);
    end;

  Sx := AW / Math.Max(1, S.W);
  Sy := AH / Math.Max(1, S.H);

  if FMode <> 2 then
    begin
      for I := 0 to S.H - 1 do
        if (I mod 20) = 0 then
          begin
            CX := PicLeft + Round(S.RowCentreAt(I) * Sx);
            Y := PicTop + Round(I * Sy);
            X1 := CX - Round(S.RowWidthAt(I) * Sx / 2);
            X2 := CX + Round(S.RowWidthAt(I) * Sx / 2);
            if X2 > X1 then Seg(C, X1, Y, X2, Y, CRed, 2);
          end;
      { the median centre and the median half width, held against the wall }
      CX := PicLeft + Round(S.RowCentreAt(S.H div 2) * Sx);
      X1 := CX - Round(S.WidthA * Sx / 2);
      X2 := CX + Round(S.WidthA * Sx / 2);
      Seg(C, X1, PicTop, X1, PicTop + AH, CGreen, 1);
      Seg(C, X2, PicTop, X2, PicTop + AH, CGreen, 1);
      Seg(C, CX, PicTop, CX, PicTop + AH, CGreen, 1, True);
      Say(C, X2 + 4, PicTop + 4, Format('A %.1f px', [S.WidthA]), 10, CGreen, True);
    end;

  CY := PicTop + AH + 6;
  Seg(C, PicLeft, CY, PicLeft + AW, CY, CRule, 1);
  Say(C, PicLeft, CY + 4, Format('A 逐行 %.1f px＝%.2f mm（4 px/mm）；B %.1f、C %.1f 都是同一个剖面上读出来的',
    [S.WidthA, S.WidthA / PxMm, S.WidthB, S.WidthC]), 9, CMuted);
  Say(C, PicLeft, CY + 24, Format('C 的 64 个站从 %.1f 到 %.1f mm：抓的是墙皮颗粒的梯度，不是缝壁',
    [S.CMinPx / PxMm, S.CMaxPx / PxMm]), 10, CInk, True);
end;

{ ------------------------------------------------------------ right card }
procedure TCrackForm.DrawWidths(const C: TCanvas; const W, H: Integer);
var
  S: TCrackScene;
  I, Y, X, N, CL, CW, CT, CH, BarW, BarH, SegW, Acc, MaxMoney, Best: Integer;
  AxisL, AxisR, LX, RX: Integer;
  RT: TCrackRoute;
  P: TDoubleArr;
  VMin, VMax, V, HalfY, HalfVal, BG, Depth: Double;
  Names: array [0 .. 2] of string;
  Cols: array [0 .. 2] of TColor;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  { the cross section: this is where B and C get their numbers, so it comes
    first - a width without a profile is a rumour }
  Say(C, 14, 6, '一 个 剖 面：横着穿过裂缝的灰度', 10, CInk, True);
  P := S.Profile;
  N := Length(P);
  CL := 46;
  CW := W - 76;
  CT := 28;
  CH := 118;
  if N > 1 then
    begin
      VMin := P[0];
      VMax := P[0];
      for I := 0 to N - 1 do
        begin
          if P[I] < VMin then VMin := P[I];
          if P[I] > VMax then VMax := P[I];
        end;
      if VMax - VMin < 12 then VMax := VMin + 12;
      Seg(C, CL, CT + CH, CL + CW, CT + CH, CMuted, 1);
      Seg(C, CL, CT, CL, CT + CH, CRule, 1);
      for I := 0 to N - 1 do
        begin
          X := CL + Round(I * CW / (N - 1));
          V := CT + CH - Round((P[I] - VMin) / (VMax - VMin) * CH);
          if I = 0 then C.MoveTo(X, Round(V)) else C.LineTo(X, Round(V));
        end;
      { half depth: the level B crosses on its way in and out }
      BG := (P[0] + P[1] + P[2] + P[N - 1] + P[N - 2] + P[N - 3]) / 6;
      Depth := BG;
      for I := 0 to N - 1 do
        if P[I] < Depth then Depth := P[I];
      HalfVal := BG - (BG - Depth) / 2;
      HalfY := CT + CH - Round((HalfVal - VMin) / (VMax - VMin) * CH);
      Seg(C, CL, Round(HalfY), CL + CW, Round(HalfY), CBlue, 1, True);
      Say(C, CL + CW - 78, Round(HalfY) - 18, '半深', 9, CBlue, True);
      Seg(C, CL, CT + CH div 2, CL + CW, CT + CH div 2, CRule, 1);
      Say(C, 8, CT + 2, '亮', 9, CMuted);
      Say(C, 8, CT + CH - 16, '暗', 9, CMuted);
      Say(C, CL, CT + CH + 4, Format('剖面 %d 点，±34 px，跨 %.0f 级灰度', [N, VMax - VMin]),
        9, CMuted);
      { C's two flanks: the steepest fall and the steepest climb }
      LX := 0;
      RX := 0;
      for I := 1 to N - 2 do
        if P[I + 1] - P[I - 1] < P[LX + 1] - P[LX - 1] + 1e-9 then LX := I;
      for I := 1 to N - 2 do
        if P[I + 1] - P[I - 1] > P[RX + 1] - P[RX - 1] - 1e-9 then RX := I;
      Seg(C, CL + Round(LX * CW / (N - 1)), CT + 4,
        CL + Round(LX * CW / (N - 1)), CT + CH, CAmber, 1, True);
      Seg(C, CL + Round(RX * CW / (N - 1)), CT + 4,
        CL + Round(RX * CW / (N - 1)), CT + CH, CAmber, 1, True);
      Say(C, CL, CT - 14, '橙色虚线＝C 找的那两级最陡梯度', 9, CAmber, True);
    end;

  { three lanes of dots on one axis, with the 6 mm line through them }
  Y := CT + CH + 38;
  Seg(C, 14, Y, W - 14, Y, CRule, 1);
  Y := Y + 8;
  Say(C, 14, Y, '同 一 帧，三 把 尺 的 读 数', 10, CInk, True);
  Say(C, 96, Y + 2, '每一根本位一个点；红线是 6 mm 的结构复核线', 9, CMuted);

  AxisL := 190;
  AxisR := W - 40;
  Names[0] := 'A 门线';
  Names[1] := 'B 半深';
  Names[2] := 'C 配对';
  Cols[0] := CBlue;
  Cols[1] := CGreen;
  Cols[2] := CAmber;

  Y := Y + 26;
  for I := 0 to 2 do
    begin
      RT := S.RouteAt(I);
      Say(C, 14, Y + 8, Names[I], 10, CInk, True);
      Seg(C, AxisL, Y + 14, AxisR, Y + 14, C_(238, 238, 234), 6);
    end;

  { A: every fourth row, so 133 dots instead of 534.  The source also has a
    loop over S.Stations here that assigns one X and one Y and draws nothing;
    it is dead code and is not carried over. }
  for I := 0 to S.H - 1 do
    if (I mod 4) = 0 then
      begin
        X := AxisL + Round((AxisR - AxisL) * S.RowWidthAt(I) / 40);
        Dot(C, X, Y + 14, 1, C_(150, 178, 210));
      end;

  Y := Y + 34;
  X := AxisL + Round((AxisR - AxisL) * S.WidthB / 40);
  Dot(C, X, Y + 14, 5, CGreen);
  Say(C, X + 8, Y + 6, FormatFloat('0.0', S.WidthB), 10, CGreen, True);

  Y := Y + 34;
  X := AxisL + Round((AxisR - AxisL) * S.WidthC / 40);
  Dot(C, X, Y + 14, 5, CAmber);
  Say(C, X + 8, Y + 6, FormatFloat('0.0', S.WidthC), 10, CAmber, True);

  { the two class lines }
  X := AxisL + Round((AxisR - AxisL) * LineGroutPx / 40);
  Seg(C, X, Y - 96, X, Y + 22, C_(200, 200, 196), 1, True);
  Say(C, X - 26, Y + 24, '1.2 mm', 8, CMuted);
  X := AxisL + Round((AxisR - AxisL) * LineStructPx / 40);
  Seg(C, X, Y - 96, X, Y + 22, CRed, 2, True);
  Say(C, X - 30, Y + 24, '6 mm 复核', 9, CRed, True);
  X := AxisL + Round((AxisR - AxisL) * S.WidthA / 40);
  Seg(C, X, Y - 96, X, Y + 22, CBlue, 1, True);

  { the bills }
  Y := Y + 48;
  Seg(C, 14, Y, W - 14, Y, CRule, 1);
  Y := Y + 8;
  Say(C, 14, Y, '三 本 账', 10, CInk, True);
  Say(C, 82, Y + 2, Format('%.0f m/年 · 灌浆 %.0f 元/m · 复核 %.0f 元/m · 返工 %.0f 元/m',
    [6000.0, 140.0, 620.0, 1050.0]), 9, CMuted);

  MaxMoney := 1;
  for I := 0 to 2 do
    if Round(S.RouteAt(I).Money) > MaxMoney then MaxMoney := Round(S.RouteAt(I).Money);
  Best := S.BestRoute;
  BarH := 18;
  for I := 0 to 2 do
    begin
      RT := S.RouteAt(I);
      Y := Y + 36 + I * 32;
      Say(C, 14, Y + 1, RT.Key + ' ' + RT.Grade, 10, CInk, I = Best);
      BarW := Round((AxisR - AxisL) * RT.Money / MaxMoney);
      if BarW < 4 then BarW := 4;
      Acc := AxisL;
      SegW := Round(BarW * RT.WorkMoney / Math.Max(RT.Money, Double(1)));
      Box(C, Acc, Y, Acc + Math.Max(SegW, 1), Y + BarH, C_(150, 152, 158));
      Inc(Acc, Math.Max(SegW, 1));
      SegW := Round(BarW * RT.MissMoney / Math.Max(RT.Money, Double(1)));
      Box(C, Acc, Y, Acc + Math.Max(SegW, 1), Y + BarH, CRed);
      Inc(Acc, Math.Max(SegW, 1));
      SegW := BarW - (Acc - AxisL);
      if SegW < 2 then SegW := 2;
      Box(C, Acc, Y, Acc + SegW, Y + BarH, C_(196, 198, 202));
      Say(C, Acc + SegW + 8, Y + 1, FormatFloat('0', RT.Money / 10000) + ' 万', 11, CInk, True);
      if I = Best then
        begin
          C.Brush.Style := bsClear;
          C.Pen.Color := CGreen;
          C.Pen.Width := 2;
          C.Rectangle(8, Y - 6, W - 16, Y + BarH + 4);
          C.Pen.Width := 1;
          Say(C, W - 84, Y + 2, '选这条', 11, CGreen, True);
        end;
    end;

  Say(C, 14, H - 44, '灰＝按读数判级要干的活 ／ 红＝读窄了、两年后返工 ／ 最右一条浅灰＝算力（不到 1 元）',
    9, CMuted);
  Say(C, 14, H - 24, 'B 说 3.0 mm 走灌浆，C 说 7.5 mm 要结构复核——同一道缝，两个等级',
    10, CRed, True);
end;

procedure TCrackForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 10, CInk);
end;

procedure TCrackForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    if FFatal <> '' then
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight, FFatal)
    else
      DrawWall(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TCrackForm.PaintCheckPaint(Sender: TObject);
begin
  try
    if FFatal <> '' then
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight, FFatal)
    else
      DrawWidths(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TCrackForm.ComboPickChange(Sender: TObject);
begin
  { the index the combo writes before FormShow is not a user choice }
  if not FSilent then Exit;
  FMode := ComboPick.ItemIndex;
  PaintPhoto.Invalidate;
  if FMode = 1 then UpdateStatus('暗侧里白的是裂缝和阴影，门线把两者一起圈进来了')
  else if FMode = 2 then UpdateStatus('白底宽度带：只看宽度，不看灰度')
  else UpdateStatus('红段每二十行一根，绿线是中位宽');
end;

procedure TCrackForm.BtnExportClick(Sender: TObject);
var
  Lst: TStringList;
  I: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('rows', '.csv');
  Lst := TStringList.Create;
  try
    Lst.Add('row,centre_x,width_px,width_mm');
    for I := 0 to FScene.H - 1 do
      Lst.Add(Format('%d,%d,%.1f,%.2f', [I, FScene.RowCentreAt(I),
        FScene.RowWidthAt(I), FScene.RowWidthAt(I) / PxMm]));
    DemoWriteCsv(Fn, Lst);
  finally
    Lst.Free;
  end;
  UpdateStatus('已导出 CSV');
end;

procedure TCrackForm.BtnAboutClick(Sender: TObject);
var
  S: TCrackScene;
  B: Integer;
begin
  S := FScene;
  B := S.BestRoute;
  ShowMessage('演示 354 ／ 墙面裂缝：一张实拍抹灰墙的照片，一道缝从上到下贯穿。'
    + sLineBreak + sLineBreak
    + Format('现场的规矩是拿尺子量：1.2 mm 以下算修饰，1.2 到 6 mm 要灌浆，'
      + '6 mm 以上得有人看结构。这一帧量出三个数：A %.1f px（%.2f mm）、'
      + 'B %.1f px（%.2f mm）、C %.1f px（%.2f mm）。',
      [S.WidthA, S.WidthA / PxMm, S.WidthB, S.WidthB / PxMm, S.WidthC, S.WidthC / PxMm])
    + sLineBreak + sLineBreak
    + Format('A：Otsu 门线 %d，逐行找离上一行最近的暗区，取游程长度，中位 %.1f px。'
      + '门线把阴影的软肩一起圈进来，所以偏宽，但它稳：上半张和下半张只差两个像素。',
      [S.Level, S.WidthA])
    + sLineBreak + sLineBreak
    + Format('B：梯度直方图定方向（实测法线 %.0f°，离水平太远就弃用、改按行取剖面），'
      + '64 个站各取一条 69 点的剖面，宽度取半深的两个交点，中位 %.1f px。'
      + '抹灰的灰浆面是亮的、缝底接近全黑，半深刻度把软肩切掉，所以比 A 窄一成。',
      [S.OrientRaw, S.WidthB])
    + sLineBreak + sLineBreak
    + Format('C：同一个剖面，取最陡的一次下降和最陡的一次上升，两点之距中位 %.1f px。'
      + '可这 64 个站从 %.1f px 一直散到 %.1f px：墙皮上最陡的那一级是颗粒，不是缝壁，'
      + '中位数看着正常，逐站的数却在 6 mm 门线上来回跳。',
      [S.WidthC, S.CMinPx, S.CMaxPx])
    + sLineBreak + sLineBreak
    + Format('结论：A %.1f mm、B %.1f mm，两条彼此独立的尺子差半个毫米，都判灌浆，这个结论可以用。'
      + 'C 的中位也在门线以下，可它的站间读数能摸到 %.1f mm——换一段墙、换一束光，'
      + 'C 就会把同一道缝报成结构复核。所以这一帧该出的不是“平均宽度”，是“区间加一句不许用 C”。',
      [S.WidthA / PxMm, S.WidthB / PxMm, S.CMaxPx / PxMm])
    + sLineBreak + sLineBreak
    + Format('账：年处理 %.0f m，灌浆 %.0f 元/m、复核 %.0f 元/m、读窄返工 %.0f 元/m。',
      [6000.0, 140.0, 620.0, 1050.0])
    + Format('C 的漏判和反复复尺把一年推到 %.0f 万；A 只 %.0f 万。选 %s 省 %.0f 万，合 %.0f 元/km。',
      [S.RouteAt(2).Money / 10000, S.RouteAt(0).Money / 10000, S.RouteAt(B).Key,
      S.GainPerYear / 10000, S.GainPerKm]));
end;

procedure TCrackForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TCrackForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: Graphics.TBitmap;
begin
  { the preview is the left card, as in the Delphi source }
  Result := False;
  Bmp := Graphics.TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := Math.Max(560, PaintPhoto.ClientWidth);
    Bmp.Height := Math.Max(400, PaintPhoto.ClientHeight);
    DrawWall(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Bmp.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Bmp.Free;
  end;
end;

function TCrackForm.SaveWindow(const AFileName: string): Boolean;
begin
  Result := CaptureForm(Self, AFileName);
end;

function TCrackForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TCrackForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TCrackForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
