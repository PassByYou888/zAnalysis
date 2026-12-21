unit _347_AppleForm;

{

  Window for demo 347 - size and colour measured on the same apple (VCL).

  Left card is the flat lay with one ring per apple, radius from the equivalent
  diameter, colour from the measured redness.  The ring is the hand that grades
  size; the fill is the eye that grades colour; they agree because they read
  the same pixels.

  Right card is the scatter the two people never get to see: diameter across,
  redness up, and the four corners mean four different prices.

      header
      KPI (apples / red / green / median diameter)
      +----------------------------+----------------------+
      | photo + rings              | diameter vs redness  |
      +----------------------------+----------------------+
      bottom: picker (ring size / fill), export, about

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Math, System.Types, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  Vcl.ExtCtrls, Vcl.Imaging.pngimage, Vcl.Imaging.jpeg,
  _347_AppleScene;

type
  TAppleForm = class(TForm)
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
    FScene: TAppleScene;
    FImg: TBitmap;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FMode: Integer;
    procedure Layout;
    procedure LoadImage;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPhoto(const C: TCanvas; const W, H: Integer);
    procedure DrawScatter(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  AppleForm347: TAppleForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_347_Apple';

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;

function IfThenColor(const ATest: Boolean; const AYes, ANo: TColor): TColor;
begin
  if ATest then Result := AYes else Result := ANo;
end;

procedure Say(const C: TCanvas; const X, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Microsoft YaHei UI';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(X, Y, S); C.Brush.Style := bsSolid;
end;

procedure SayNum(const C: TCanvas; const XRight, Y: Integer; const S: string;
  const ASize: Integer; const AColor: TColor; const ABold: Boolean = False);
begin
  C.Font.Name := 'Consolas';
  C.Font.Size := ASize;
  C.Font.Color := AColor;
  if ABold then C.Font.Style := [fsBold] else C.Font.Style := [];
  C.Brush.Style := bsClear;
  C.Brush.Style := bsClear; C.TextOut(XRight - C.TextWidth(S), Y, S); C.Brush.Style := bsSolid;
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

procedure TPaintCenter(const C: TCanvas; const X, Y, R: Integer; const AFill: TColor);
begin
  C.Brush.Color := AFill;
  C.Brush.Style := bsSolid;
  C.Pen.Color := AFill;
  C.Ellipse(X - R, Y - R, X + R, Y + R);
  C.Brush.Style := bsClear;
end;

procedure TPaintRing(const C: TCanvas; const X, Y, R: Integer; const AColor: TColor);
begin
  C.Brush.Style := bsClear;
  C.Pen.Color := AColor;
  C.Pen.Width := 2;
  C.Ellipse(X - R, Y - R, X + R, Y + R);
  C.Pen.Width := 1;
end;

procedure TAppleForm.FormCreate(Sender: TObject);
begin
  FOutDir := DemoExeDir;

  CDesk := C_(238, 235, 230);
  CCard := C_(255, 255, 255);
  CRule := C_(214, 210, 203);
  CInk := C_(34, 31, 28);
  CMuted := C_(118, 112, 104);
  CRed := C_(176, 54, 40);
  CGreen := C_(32, 106, 74);
  CBlue := C_(40, 74, 128);
  CAmber := C_(186, 128, 26);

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

  Caption := '347 苹果分级 — 大小是手量的，颜色是眼看的，其实是同一批像素';
  LblTitle.Caption := '一 个 苹 果 两 个 人 判';
  LblSub.Caption := '347 · 800×534 平铺实拍 · 饱和度分割 · 逐个量直径与红度';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '照 片 上 打 圈';
  LblPhotoTag.Caption := '圈半径＝等效直径；圈色＝测出来的红度';
  LblCheckTitle.Caption := '大 小 对 红 度';
  LblCheckTag.Caption := '散点上一眼看见混级在哪';

  LblPickCap.Caption := '看什么';
  BtnExport.Caption := '导出逐果';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('圈 + 填色');
  ComboPick.Items.Add('只画圈（看大小）');
  ComboPick.Items.Add('只填色（看颜色）');
  ComboPick.ItemIndex := 0;

  FImg := TBitmap.Create;

  FScene := TAppleScene.Create;
  try
    FScene.Prepare;
    LoadImage;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TAppleForm.LoadImage;
var
  Png: TPngImage;
  Jpg: TJPEGImage;
  Fn: string;
begin
  Fn := DemoOutFile('photos_apple_flatlay', '.jpg');
  if not FileExists(Fn) then
    Fn := TPath.Combine(ExtractFilePath(ParamStr(0)), 'apple_flatlay.jpg');
  if not FileExists(Fn) then Exit;
  if SameText(ExtractFileExt(Fn), '.png') then
    begin
      Png := TPngImage.Create;
      try
        Png.LoadFromFile(Fn);
        FImg.Assign(Png);
      finally
        Png.Free;
      end;
    end
  else
    begin
      Jpg := TJPEGImage.Create;
      try
        Jpg.LoadFromFile(Fn);
        FImg.Assign(Jpg);
      finally
        Jpg.Free;
      end;
    end;
end;

procedure TAppleForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FImg.Free;
end;

procedure TAppleForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('圈一样大的是同级，颜色不一样的是两批');
end;

procedure TAppleForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TAppleForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，圈与散点按新尺寸重算');
  FReady := True;
end;

procedure TAppleForm.Layout;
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

  W := PanelBody.ClientWidth;
  CardPhoto.Width := W * 58 div 100;
  if CardPhoto.Width < 460 then CardPhoto.Width := 460;
  if CardPhoto.Width > W - 330 then CardPhoto.Width := W - 330;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TAppleForm.UpdateKpi;
var
  S: TAppleScene;
begin
  S := FScene;
  Cap1.Caption := '区 域';
  Val1.Caption := IntToStr(S.RegionCount) + ' 块';
  Det1.Caption := IntToStr(S.ClusterCount) + ' 个大团 + ' + IntToStr(S.SingleCount) + ' 个单果';

  Cap2.Caption := '红 / 绿';
  Val2.Caption := IntToStr(S.RedCount) + ' : ' + IntToStr(S.GreenCount);
  Det2.Caption := '红度阈值 12';

  Cap3.Caption := '单 果 直 径';
  Val3.Caption := FormatFloat('0.0', S.MedianDiameter) + ' px';
  Det3.Caption := '只对散开的单果量';

  Cap4.Caption := '红 面 积 占 比';
  Val4.Caption := FormatFloat('0.0', S.RedSharePct) + '%';
  Det4.Caption := '块数只占 ' + FormatFloat('0.0', S.RedRegionShare) + '%';
end;

procedure TAppleForm.UpdateStatus(const ANote: string);
var
  S: TAppleScene;
begin
  S := FScene;
  LblStatus.Caption := Format('%d 果 ／ %d 红 %d 绿 ／ 直径中位 %.1f px ／ 红度中位 %.1f ｜ %s',
    [S.RegionCount, S.RedCount, S.GreenCount, S.MedianDiameter, S.MedianRedness, ANote]);
end;

procedure TAppleForm.DrawPhoto(const C: TCanvas; const W, H: Integer);
var
  S: TAppleScene;
  I, Left, Top, AW, AH, R: Integer;
  Sc, Sx, Sy: Double;
  A: TApple;
  function MX(const V: Double): Integer;
  begin
    Result := Left + Round(V * Sx);
  end;
  function MY(const V: Double): Integer;
  begin
    Result := Top + Round(V * Sy);
  end;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '在原图上直接量', 10, CInk, True);
  Say(C, 14, 26, Format('原图 %dx%d，饱和度阈值 %d，前景占 %.1f%%', [S.Width, S.Height,
    S.Level, S.MaskPct]), 8, CMuted);

  Left := 14;
  Top := 48;
  AW := W - 28;
  AH := H - Top - 38;
  if AH < 120 then AH := 120;

  if (FImg.Width > 0) and (FImg.Height > 0) then
    begin
      if AW / FImg.Width < AH / FImg.Height then Sc := AW / FImg.Width
      else Sc := AH / FImg.Height;
      AW := Round(FImg.Width * Sc);
      AH := Round(FImg.Height * Sc);
      C.Brush.Style := bsSolid;
      C.StretchDraw(Rect(Left, Top, Left + AW, Top + AH), FImg);
      C.Brush.Style := bsClear;
      C.Pen.Color := CMuted;
      C.Rectangle(Left, Top, Left + AW, Top + AH);
      C.Pen.Width := 1;
    end;
  Sx := AW / Max(1, S.Width);
  Sy := AH / Max(1, S.Height);

  for I := 0 to S.RegionCount - 1 do
    begin
      A := S.Apple(I);
      R := Round(A.Diameter / 2 * (Sx + Sy) / 2);
      if R < 3 then R := 3;
      if FMode = 2 then
        begin
          TPaintCenter(C, MX(A.Cx), MY(A.Cy), Max(3, R - 2),
            IfThenColor(A.IsRed, C_(198, 96, 78), C_(96, 146, 96)));
        end;
      if FMode = 0 then
        TPaintRing(C, MX(A.Cx), MY(A.Cy), R, IfThenColor(A.IsRed, CRed, CGreen));
      if FMode = 1 then
        TPaintRing(C, MX(A.Cx), MY(A.Cy), R, CBlue);
    end;

  Say(C, 14, H - 20, Format('红 %d 个（圈红）／ 绿 %d 个（圈绿）／ 直径中位 %.1f px',
    [S.RedCount, S.GreenCount, S.MedianDiameter]), 8, CRed, True);
end;

procedure TAppleForm.DrawScatter(const C: TCanvas; const W, H: Integer);
var
  S: TAppleScene;
  I, L, T, B, R, PX, PY, Mid: Integer;
  A: TApple;
  MinD, MaxD, MaxR: Double;
  function XOf(const D: Double): Integer;
  begin
    if MaxD - MinD < 1e-6 then Result := L + (R - L) div 2
    else Result := L + Round((R - L) * (D - MinD) / (MaxD - MinD));
  end;
  function YOf(const V: Double): Integer;
  begin
    Result := B - Round((B - T) * (V + 40) / (2 * 40 + MaxR));
  end;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '大小对红度', 9, CInk, True);
  Say(C, 14, 24, '横轴直径 px，纵轴红度（R−G）；竖线是直径中位', 7, CMuted);

  MinD := 1e9;
  MaxD := -1e9;
  MaxR := 10;
  for I := 0 to S.RegionCount - 1 do
    begin
      A := S.Apple(I);
      if A.Diameter < MinD then MinD := A.Diameter;
      if A.Diameter > MaxD then MaxD := A.Diameter;
      if Abs(A.Redness) > MaxR then MaxR := Abs(A.Redness);
    end;
  if MinD > MaxD then
    begin
      MinD := 0;
      MaxD := 1;
    end;

  L := 46; T := 46; R := W - 20; B := H - 96;
  if B - T < 120 then B := T + 120;

  Seg(C, L, T, L, B, CInk);
  Seg(C, L, B, R, B, CInk);

  Mid := XOf(S.MedianDiameter);
  Seg(C, Mid, T, Mid, B, C_(216, 212, 205));
  Seg(C, L, YOf(0), R, YOf(0), C_(216, 212, 205));
  Say(C, Mid + 3, B + 2, '中位', 7, CMuted);
  Say(C, L + 2, YOf(0) - 14, '红度 0', 7, CMuted);

  for I := 0 to S.RegionCount - 1 do
    begin
      A := S.Apple(I);
      PX := XOf(A.Diameter);
      PY := YOf(A.Redness);
      TPaintCenter(C, PX, PY, 4, IfThenColor(A.IsRed, C_(196, 74, 56), C_(56, 122, 88)));
    end;

  Say(C, 14, B + 18, Format('直径 %.0f–%.0f px，红度 %.0f 到 %.0f', [MinD, MaxD,
    -MaxR, MaxR]), 7, CMuted);

  Say(C, 14, H - 74, Format('红 %d 块，绿 %d 块 —— 块数说红果是少数', [S.RedCount, S.GreenCount]),
    8, CInk, True);
  Say(C, 14, H - 52, Format('红面积 %.1f%%，绿面积 %.1f%% —— 面积说红果是半边天',
    [S.RedSharePct, 100 - S.RedSharePct]), 8, CMuted);
  Say(C, 14, H - 30, Format('按面积折价：%.2f 元；按块数报价，红果会被低估一半。',
    [S.RedValue]), 8, CRed);
end;

procedure TAppleForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TAppleForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPhoto(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TAppleForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawScatter(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TAppleForm.ComboPickChange(Sender: TObject);
begin
  FMode := ComboPick.ItemIndex;
  PaintPhoto.Invalidate;
  if FMode = 1 then UpdateStatus('只画圈：圈大的确实是大的')
  else if FMode = 2 then UpdateStatus('只填色：红绿一眼分开，大小看不出来')
  else UpdateStatus('圈管大小，色管颜色，互不干扰');
end;

procedure TAppleForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  A: TApple;
  Fn: string;
begin
  Fn := DemoOutFile('apples', '.csv');
  L := TStringList.Create;
  try
    L.Add('id,area,cx,cy,diameter_px,redness,is_red,clump');
    for I := 0 to FScene.RegionCount - 1 do
      begin
        A := FScene.Apple(I);
        L.Add(Format('%d,%d,%.1f,%.1f,%.1f,%.1f,%d,%d', [I, A.Area, A.Cx, A.Cy,
          A.Diameter, A.Redness, Ord(A.IsRed), Ord(A.Area >= 4000)]));
      end;
    L.SaveToFile(Fn, TEncoding.UTF8);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 ' + ExtractFileName(Fn));
end;

procedure TAppleForm.BtnAboutClick(Sender: TObject);
var
  S: TAppleScene;
begin
  S := FScene;
  ShowMessage('演示 347 ／ 苹果分级：一张 800×534 的平铺实拍。'
    + sLineBreak + sLineBreak
    + Format('饱和度平面上 Otsu 切到 %d，前景占 %.1f%%，分出 %d 块区域：'
      + '红 %d 块、绿 %d 块。单果直径中位 %.1f px。',
      [S.Level, S.MaskPct, S.RegionCount, S.RedCount, S.GreenCount, S.MedianDiameter])
    + sLineBreak + sLineBreak
    + '为什么用饱和度而不是红度来分割：青果的 R−G 是负的，按红度切会把青果整片漏掉。'
      + '饱和度（max−min）对红果青果都亮，只对白皮带无感，分完再逐个算红度才是分级。'
    + sLineBreak + sLineBreak
    + Format('红果只占 %.1f%% 的块数，却占 %.1f%% 的面积 —— 它们挨在一起，'
      + '连通域把好几颗算成一块。按块数报价，红果的价格直接腰斩。',
      [S.RedRegionShare, S.RedSharePct])
    + sLineBreak + sLineBreak
    + Format('按面积折算：整批约 %.2f kg，按红绿分别计价 %.2f 元。',
      [S.CropWeightKg, S.RedValue]));
end;

procedure TAppleForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TAppleForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: TBitmap;
  Png: TPngImage;
begin
  Result := False;
  Bmp := TBitmap.Create;
  Png := TPngImage.Create;
  try
    Bmp.Width := Max(560, PaintPhoto.ClientWidth);
    Bmp.Height := Max(400, PaintPhoto.ClientHeight);
    DrawPhoto(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Png.Assign(Bmp);
    ForceDirectories(ExtractFilePath(AFileName));
    Png.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Png.Free;
    Bmp.Free;
  end;
end;

function TAppleForm.SaveWindow(const AFileName: string): Boolean;
var
  DC: HDC;
  Bmp: TBitmap;
  Jpg: TJPEGImage;
begin
  Result := False;
  DC := GetDC(Handle);
  Bmp := TBitmap.Create;
  Jpg := TJPEGImage.Create;
  try
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, DC, 0, 0, SRCCOPY);
    Jpg.CompressionQuality := 88;
    Jpg.Assign(Bmp);
    ForceDirectories(ExtractFilePath(AFileName));
    Jpg.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Jpg.Free;
    Bmp.Free;
    ReleaseDC(Handle, DC);
  end;
end;

function TAppleForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TAppleForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TAppleForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
