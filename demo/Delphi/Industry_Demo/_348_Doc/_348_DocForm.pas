unit _348_DocForm;

{

  Window for demo 348 - the crooked sheet (VCL).

  Left card is the page as it came off the bed, with the measured tilt drawn
  across it and the rectangle the crop will keep.  Toggle to see the rotated
  crop and the rows the projection found.

  Right card is the sweep: concentration of the row histogram against the
  candidate angle.  The peak is where the paper really sits, and it is worth a
  couple of degrees of blur to every OCR that reads the page afterwards.

      header
      KPI (tilt / rows / contrast / money per year)
      +----------------------------+----------------------+
      | page, tilt line, crop box  | score vs angle       |
      +----------------------------+----------------------+
      bottom: picker (before / after / rows), export, about

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Math, System.Types, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  Vcl.ExtCtrls, Vcl.Imaging.pngimage, Vcl.Imaging.jpeg,
  _348_DocScene;

type
  TDocForm = class(TForm)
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
    FScene: TDocScene;
    FPage: TBitmap;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    FMode: Integer;
    procedure Layout;
    procedure LoadPage;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawPage(const C: TCanvas; const W, H: Integer);
    procedure DrawSweep(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  DocForm348: TDocForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_348_Doc';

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
  C.Brush.Style := bsClear; C.TextOut(X, Y, S); C.Brush.Style := bsSolid;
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

procedure Dot(const C: TCanvas; const X, Y, R: Integer; const AFill: TColor);
begin
  C.Brush.Color := AFill;
  C.Brush.Style := bsSolid;
  C.Pen.Color := AFill;
  C.Ellipse(X - R, Y - R, X + R, Y + R);
  C.Brush.Style := bsClear;
end;

procedure TDocForm.FormCreate(Sender: TObject);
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

  Caption := '348 歪页校正 — 0.25 度肉眼看不出来，行投影看得出来';
  LblTitle.Caption := '歪 了 四 分 之 一 度';
  LblSub.Caption := '348 · 1280×1707 手机拍摄 · 39 行字，横跨 1280 px 斜 5.6 px';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '原 图 与 角 度';
  LblPhotoTag.Caption := '红线是量出来的倾角，蓝框是裁剪框';
  LblCheckTitle.Caption := '角 度 扫 描';
  LblCheckTag.Caption := '行投影在这个角度最集中';

  LblPickCap.Caption := '看什么';
  BtnExport.Caption := '导出行表';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('原图 + 角度');
  ComboPick.Items.Add('校正后的裁图');
  ComboPick.Items.Add('裁图 + 行条');
  ComboPick.ItemIndex := 0;

  FPage := TBitmap.Create;

  FScene := TDocScene.Create;
  try
    FScene.Prepare;
    LoadPage;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TDocForm.LoadPage;
var
  Png: TPngImage;
  Jpg: TJPEGImage;
  Fn: string;
begin
  Fn := TPath.Combine(ExtractFilePath(ParamStr(0)), 'doc_scan.png');
  if not FileExists(Fn) then
    Fn := DemoOutFile('photos_doc_scan', '.jpg');
  if not FileExists(Fn) then Exit;
  if SameText(ExtractFileExt(Fn), '.png') then
    begin
      Png := TPngImage.Create;
      try
        Png.LoadFromFile(Fn);
        FPage.Assign(Png);
      finally
        Png.Free;
      end;
    end
  else
    begin
      Jpg := TJPEGImage.Create;
      try
        Jpg.LoadFromFile(Fn);
        FPage.Assign(Jpg);
      finally
        Jpg.Free;
      end;
    end;
end;

procedure TDocForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
  FPage.Free;
end;

procedure TDocForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('先量角度，再转，再数行');
end;

procedure TDocForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TDocForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，角度线按新尺寸重算');
  FReady := True;
end;

procedure TDocForm.Layout;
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
  CardPhoto.Width := W * 56 div 100;
  if CardPhoto.Width < 460 then CardPhoto.Width := 460;
  if CardPhoto.Width > W - 340 then CardPhoto.Width := W - 340;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TDocForm.UpdateKpi;
var
  S: TDocScene;
begin
  S := FScene;
  Cap1.Caption := '倾 角';
  Val1.Caption := FormatFloat('0.00', S.Angle) + '°';
  Det1.Caption := '以 0 度为参照';

  Cap2.Caption := '文 字 行';
  Val2.Caption := IntToStr(S.LineCount) + ' 行';
  Det2.Caption := '行高中位 ' + FormatFloat('0.0', S.MedianLineHeight) + ' px';

  Cap3.Caption := '对 比 度';
  Val3.Caption := FormatFloat('0', S.ContrastHigh - S.ContrastLow);
  Det3.Caption := '5%–95% 灰度跨度';

  Cap4.Caption := '省 下 的 钱';
  Val4.Caption := FormatFloat('0', S.GainPerYear) + ' 元';
  Det4.Caption := FormatFloat('0.000', S.GainPerPage) + ' 元/页 · 年';
end;

procedure TDocForm.UpdateStatus(const ANote: string);
var
  S: TDocScene;
begin
  S := FScene;
  LblStatus.Caption := Format('偏 %.2f 度＝横跨 %d px 斜 %.1f px ／ %d 行 ／ %s',
    [S.Angle, S.Width, Abs(Tan(S.Angle * Pi / 180)) * S.Width, S.LineCount, ANote]);
end;

procedure TDocForm.DrawPage(const C: TCanvas; const W, H: Integer);
var
  S: TDocScene;
  L, T, AW, AH, I, BX1, BY1, BX2, BY2, ATop, ABot: Integer;
  Sc, Sx, Sy: Double;
  R: TRect;
  Src: TBitmap;
  function MX(const V: Double): Integer;
  begin
    Result := L + Round(V * Sx);
  end;
  function MY(const V: Double): Integer;
  begin
    Result := T + Round(V * Sy);
  end;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '纸 上 的 角 度', 10, CInk, True);
  Say(C, 14, 26, Format('%dx%d，Otsu %d，墨点占 %.1f%%，候选角 −6…6 度',
    [S.Width, S.Height, S.Level, S.InkPct]), 8, CMuted);

  L := 14;
  T := 48;
  AW := W - 28;
  AH := H - T - 40;
  if AH < 120 then AH := 120;

  if FMode = 0 then Src := FPage else Src := S.CropBitmap;
  if (Src <> nil) and (Src.Width > 0) and (Src.Height > 0) then
    begin
      if AW / Src.Width < AH / Src.Height then Sc := AW / Src.Width
      else Sc := AH / Src.Height;
      AW := Round(Src.Width * Sc);
      AH := Round(Src.Height * Sc);
      C.Brush.Style := bsSolid;
      C.StretchDraw(Rect(L, T, L + AW, T + AH), Src);
      C.Brush.Style := bsClear;
      C.Pen.Color := CMuted;
      C.Rectangle(L, T, L + AW, T + AH);
      C.Pen.Width := 1;
    end;

  if FMode = 0 then
    begin
      Sx := AW / Max(1, S.Width);
      Sy := AH / Max(1, S.Height);
      R := S.CropRect;
      BX1 := MX(R.Left);
      BY1 := MY(R.Top);
      BX2 := MX(R.Right);
      BY2 := MY(R.Bottom);
      C.Brush.Style := bsClear;
      C.Pen.Color := CBlue;
      C.Pen.Width := 2;
      C.Rectangle(BX1, BY1, BX2, BY2);
      C.Pen.Width := 1;

      { the tilt: a line across the middle of the sheet at the measured angle }
      Seg(C, L, T + AH div 2,
        L + AW, T + AH div 2 + Round(AW * Tan(S.Angle * Pi / 180)), CRed, 2);
      Dot(C, L + AW div 2, T + AH div 2 + Round(AW div 2 * Tan(S.Angle * Pi / 180)),
        4, CRed);
      Say(C, BX1 + 4, BY1 + 3, '裁剪框', 8, CBlue, True);
      Say(C, L + 6, T + AH div 2 - 20,
        Format('倾角 %.2f°', [S.Angle]), 9, CRed, True);
    end
  else
    begin
      Sx := AW / Max(1, S.CropBitmap.Width);
      Sy := AH / Max(1, S.CropBitmap.Height);
      if FMode = 2 then
        for I := 0 to S.LineCount - 1 do
          if S.LineAt(I, ATop, ABot) then
            begin
              C.Brush.Color := CAmber;
              C.Brush.Style := bsSolid;
              C.FillRect(Rect(L, T + Round(ATop * Sy), L + AW,
                T + Round((ABot + 1) * Sy)));
            end;
      C.Brush.Style := bsClear;
      Say(C, L + 6, T + 4, Format('裁图 %dx%d，%d 行文字', [S.CropBitmap.Width,
        S.CropBitmap.Height, S.LineCount]), 8, CInk, True);
    end;

  Say(C, 14, H - 22, Format('倾角 %.2f 度 ／ 行高中位 %.0f px ／ 墨点 %.1f%%',
    [S.Angle, S.MedianLineHeight, S.CropInkPct]), 8, CInk, True);
end;

procedure TDocForm.DrawSweep(const C: TCanvas; const W, H: Integer);
var
  S: TDocScene;
  I, N, L, T, B, R, PX, PY, ZeroX, PeakX: Integer;
  AAngle, AScore, MinA, MaxA, MinS, MaxS: Double;
  function XOf(const AValue: Double): Integer;
  begin
    if Abs(MaxA - MinA) < 1e-9 then Result := L + (R - L) div 2
    else Result := L + Round((R - L) * (AValue - MinA) / (MaxA - MinA));
  end;
  function YOf(const AValue: Double): Integer;
  begin
    if MaxS - MinS < 1e-12 then Result := B
    else Result := B - Round((B - T) * (AValue - MinS) / (MaxS - MinS));
  end;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '行 投 影 有 多 集 中', 10, CInk, True);
  Say(C, 14, 26, '横轴候选角（度），纵轴 Σ(row²)/N²', 8, CMuted);

  N := S.SweepCount;
  if N < 2 then Exit;
  MinA := 1e9;
  MaxA := -1e9;
  MinS := 1e18;
  MaxS := -1e18;
  for I := 0 to N - 1 do
    if S.SweepAt(I, AAngle, AScore) then
      begin
        if AAngle < MinA then MinA := AAngle;
        if AAngle > MaxA then MaxA := AAngle;
        if AScore < MinS then MinS := AScore;
        if AScore > MaxS then MaxS := AScore;
      end;
  MinS := MinS * 0.96;
  MaxS := MaxS * 1.02;

  L := 46;
  T := 52;
  R := W - 20;
  B := T + 150;
  if B > H - 96 then B := H - 96;
  if B - T < 90 then B := T + 90;

  Seg(C, L, T, L, B, CInk);
  Seg(C, L, B, R, B, CInk);

  ZeroX := XOf(0);
  Seg(C, ZeroX, T, ZeroX, B, C_(216, 212, 205));
  Say(C, ZeroX + 3, B + 3, '0°', 7, CMuted);

  for I := 0 to N - 1 do
    if S.SweepAt(I, AAngle, AScore) then
      begin
        PX := XOf(AAngle);
        PY := YOf(AScore);
        Dot(C, PX, PY, 3, C_(90, 104, 132));
      end;

  PeakX := XOf(S.Angle);
  Seg(C, PeakX, T, PeakX, B, CRed, 2);
  Say(C, PeakX + 4, T + 2, Format('%.2f°', [S.Angle]), 9, CRed, True);

  Say(C, L + 2, T + 2, Format('%.4f', [MaxS]), 7, CMuted);
  Say(C, L + 2, B - 14, Format('%.4f', [MinS]), 7, CMuted);

  Say(C, 14, B + 22, Format('0 度处 %.4f，峰值处集中 %.1f%%',
    [S.ZeroScore, S.GainPct]), 8, CInk, True);
  Say(C, 14, B + 44, Format('扫了 %d 个候选角；细扫 0.05 度一档，够 OCR 用', [N]), 7, CMuted);

  Say(C, 14, H - 84, Format('人工摆正 %.1f 秒/页 × %s 页/年 × %d 元/时 = %.0f 元',
    [S.SecondsPerPage, FormatFloat('#,##0', S.PagesPerYear), Round(S.YuanPerHour),
    S.LaborSaved]), 7, CMuted);
  Say(C, 14, H - 62, Format('返工 %.0f%% × %.1f 元/页 = %.0f 元；软件 %.2f 元/页 = %.0f 元',
    [S.ReworkShare * 100, S.ReworkYuanPerPage, S.ReworkSaved, S.SoftwareYuanPerPage,
    S.SoftwareCost]), 7, CMuted);
  Say(C, 14, H - 40, Format('净省 %.0f 元/年。一行代码换掉的，是每人每天两秒。',
    [S.GainPerYear]), 9, CRed, True);
end;

procedure TDocForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TDocForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawPage(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TDocForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawSweep(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TDocForm.ComboPickChange(Sender: TObject);
begin
  FMode := ComboPick.ItemIndex;
  PaintPhoto.Invalidate;
  if FMode = 1 then UpdateStatus('转过来一看，纸边是直的')
  else if FMode = 2 then UpdateStatus('行条一段一段，密的地方是表格')
  else UpdateStatus('原图上的框就是后面要保留的区域');
end;

procedure TDocForm.BtnExportClick(Sender: TObject);
var
  Lst: TStringList;
  I, ATop, ABot: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('rows', '.csv');
  Lst := TStringList.Create;
  try
    Lst.Add('line,top_px,bottom_px,height_px');
    for I := 0 to FScene.LineCount - 1 do
      if FScene.LineAt(I, ATop, ABot) then
        Lst.Add(Format('%d,%d,%d,%d', [I + 1, ATop, ABot, ABot - ATop + 1]));
    Lst.SaveToFile(Fn, TEncoding.UTF8);
  finally
    Lst.Free;
  end;
  UpdateStatus('已导出 ' + ExtractFileName(Fn));
end;

procedure TDocForm.BtnAboutClick(Sender: TObject);
var
  S: TDocScene;
begin
  S := FScene;
  ShowMessage('演示 348 ／ 歪页校正：一张 1280×1707 的实拍表格。'
    + sLineBreak + sLineBreak
    + Format('Otsu 灰度阈值 %d，墨点 %.1f%%。把每个墨点按候选角投到行上，'
      + '在 %.2f 度处投影最集中，比 0 度集中 %.2f%%。',
      [S.Level, S.InkPct, S.Angle, S.GainPct])
    + sLineBreak + sLineBreak
    + Format('这才是一张纸的真实歪法：不是两度，是 %.2f 度。横跨 %d px 就差 %.1f px，'
      + '而行高中位只有 %.0f px —— 相当于一行的墨压到下一行头上。人眼看不出来，'
      + '行投影看得出来，因为它是拿三十万个墨点投票。',
      [S.Angle, S.Width, Abs(Tan(S.Angle * Pi / 180)) * S.Width, S.MedianLineHeight])
    + sLineBreak + sLineBreak
    + '为什么不用霍夫直线：表格线只有几条，字有几百行。行投影用的是全部墨点，'
      + '一个参数的统计量，比拟合直线稳，也快。'
    + sLineBreak + sLineBreak
    + Format('转正后裁到 %dx%d，投影出 %d 行，对比度 %.0f-%.0f，'
      + '墨点占 %.1f%%。',
      [S.CropBitmap.Width, S.CropBitmap.Height, S.LineCount, S.ContrastLow,
      S.ContrastHigh, S.CropInkPct])
    + sLineBreak + sLineBreak
    + Format('账：人工摆正 %.0f 元/年，返工 %.0f 元/年，软件 %.0f 元/年，净省 %.0f 元。',
      [S.LaborSaved, S.ReworkSaved, S.SoftwareCost, S.GainPerYear]));
end;

procedure TDocForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TDocForm.SavePreview(const AFileName: string): Boolean;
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
    DrawPage(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Png.Assign(Bmp);
    ForceDirectories(ExtractFilePath(AFileName));
    Png.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Png.Free;
    Bmp.Free;
  end;
end;

function TDocForm.SaveWindow(const AFileName: string): Boolean;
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

function TDocForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TDocForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TDocForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
