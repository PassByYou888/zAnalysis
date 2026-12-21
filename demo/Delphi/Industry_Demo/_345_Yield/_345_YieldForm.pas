unit _345_YieldForm;

{

  Window for demo 345 - the yield cascade (VCL).

  Left card is 1000 boards as a grid, forty across, twenty-five down.  Grey
  boards ship.  A coloured cell is a board that died at that step, so the shape
  of the colour tells you which step is eating the yard.

  Right card is five bars that all look healthy, the product they multiply to,
  and the one number that matters: what +1 point on any step actually buys.

      header
      KPI (line yield / shipped / scrap / needed per step)
      +----------------------------+----------------------+
      | 1000-board grid            | five bars + leverage |
      +----------------------------+----------------------+
      bottom: improvement picker, export, about

}

interface

uses
  IndustryDemo.Files,
  Winapi.Windows,
  System.SysUtils, System.Classes, System.Math, System.Types, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  Vcl.ExtCtrls, Vcl.Imaging.pngimage, Vcl.Imaging.jpeg,
  _345_YieldScene;

type
  TYieldForm = class(TForm)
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
    FScene: TYieldScene;
    FOutDir: string;
    FFatal: string;
    FReady: Boolean;
    procedure Layout;
    procedure UpdateKpi;
    procedure UpdateStatus(const ANote: string);
    procedure DrawGrid(const C: TCanvas; const W, H: Integer);
    procedure DrawSteps(const C: TCanvas; const W, H: Integer);
    procedure DrawFault(const C: TCanvas; const W, H: Integer; const AMsg: string);
  public
    function SavePreview(const AFileName: string): Boolean;
    function SaveWindow(const AFileName: string): Boolean;
    function ReportText: string;
    function FaultCount: Integer;
    procedure ForceRender;
  end;

var
  YieldForm345: TYieldForm;

implementation

{$R *.dfm}

const
  DemoFolder = '_345_Yield';
  Cols = 40;
  Rows = 25;

function C_(const R, G, B: Byte): TColor;
begin
  Result := TColor(R or (G shl 8) or (B shl 16));
end;

var
  CDesk, CCard, CRule, CInk, CMuted, CRed, CGreen, CBlue, CAmber: TColor;
  CStep: array [0 .. 4] of TColor;

function IfThenColor(const ATest: Boolean; const AYes, ANo: TColor): TColor;
begin
  if ATest then Result := AYes else Result := ANo;
end;

function IfThenStr(const ATest: Boolean; const AYes, ANo: string): string;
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

procedure TYieldForm.FormCreate(Sender: TObject);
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

  CStep[0] := C_(176, 54, 40);
  CStep[1] := C_(196, 108, 54);
  CStep[2] := C_(186, 128, 26);
  CStep[3] := C_(122, 138, 48);
  CStep[4] := C_(108, 74, 122);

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

  Caption := '345 良率 — 每一步都 98%，整线只有 92.4%';
  LblTitle.Caption := '一 千 块 板 的 去 向';
  LblSub.Caption := '345 · 五道工序 99.2 / 98.6 / 97.9 / 98.4 / 98.1';
  BtnClose.Caption := '关闭';

  LblPhotoTitle.Caption := '一 千 块 板';
  LblPhotoTag.Caption := '灰＝出货；彩色＝死在这一步';
  LblCheckTitle.Caption := '五 根 都 是 好 柱 子';
  LblCheckTag.Caption := '乘起来才知道它们是同一根绳子上的五个结';

  LblPickCap.Caption := '给哪一步加 1 点';
  BtnExport.Caption := '导出分步报废';
  BtnAbout.Caption := '关于';

  ComboPick.Items.Clear;
  ComboPick.Items.Add('保持现状');
  ComboPick.Items.Add('贴片 +1 点');
  ComboPick.Items.Add('回流焊 +1 点');
  ComboPick.Items.Add('插件 +1 点');
  ComboPick.Items.Add('波峰焊 +1 点');
  ComboPick.Items.Add('功能测试 +1 点');
  ComboPick.ItemIndex := 0;

  FScene := TYieldScene.Create;
  try
    FScene.Prepare;
  except
    on E: Exception do FFatal := E.ClassName + ': ' + E.Message;
  end;
end;

procedure TYieldForm.FormDestroy(Sender: TObject);
begin
  FScene.Free;
end;

procedure TYieldForm.FormShow(Sender: TObject);
begin
  Layout;
  UpdateKpi;
  UpdateStatus('每一格都是一整块板，彩色的是回不来的那 76 块');
end;

procedure TYieldForm.FormResize(Sender: TObject);
begin
  if TimerResize <> nil then
    begin
      TimerResize.Enabled := False;
      TimerResize.Enabled := True;
    end;
end;

procedure TYieldForm.TimerResizeTimer(Sender: TObject);
begin
  TimerResize.Enabled := False;
  Layout;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FReady then UpdateStatus('窗口变了，格子按新的短边重算');
  FReady := True;
end;

procedure TYieldForm.Layout;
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
  CardPhoto.Width := W * 52 div 100;
  if CardPhoto.Width < 460 then CardPhoto.Width := 460;
  if CardPhoto.Width > W - 360 then CardPhoto.Width := W - 360;
  if CardPhoto.Width < 300 then CardPhoto.Width := 300;
end;

procedure TYieldForm.UpdateKpi;
var
  S: TYieldScene;
begin
  S := FScene;
  Cap1.Caption := '整 线';
  Val1.Caption := FormatFloat('0.00', S.LineYield * 100) + '%';
  Det1.Caption := '五步相乘，不是相加';

  Cap2.Caption := '出 货';
  Val2.Caption := IntToStr(S.ShippedCount) + ' 块';
  Det2.Caption := '一共 1,000 块';

  Cap3.Caption := '废 板';
  Val3.Caption := IntToStr(S.ScrapCount) + ' 块';
  Det3.Caption := '没有一块是"坏工序"造成的';

  Cap4.Caption := '要 98% 需 要';
  Val4.Caption := FormatFloat('0.00', S.NeededPerStep * 100) + '%';
  Det4.Caption := '每一步，而不是某一步';
end;

procedure TYieldForm.UpdateStatus(const ANote: string);
var
  S: TYieldScene;
begin
  S := FScene;
  LblStatus.Caption := Format('整线 %.2f%% ／ 出货 %d ／ 废 %d ／ 任意一步 +1 点只有 %.1f 块 ｜ %s',
    [S.LineYield * 100, S.ShippedCount, S.ScrapCount, S.GainBoards(2), ANote]);
end;

procedure TYieldForm.DrawGrid(const C: TCanvas; const W, H: Integer);
var
  S: TYieldScene;
  I, R, K, X0, Y0, Cell, Gap, Left, Top: Integer;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;

  Say(C, 14, 6, '一千块板，四十乘二十五', 10, CInk, True);
  Say(C, 14, 26, Format('灰＝出货 %d 块；彩色＝废 %d 块，颜色是它死在哪一步',
    [S.ShippedCount, S.ScrapCount]), 8, CMuted);

  Left := 16;
  Top := 50;
  Cell := (W - 32) div Cols;
  if (H - Top - 26) div Rows < Cell then Cell := (H - Top - 26) div Rows;
  if Cell < 3 then Cell := 3;
  Gap := 0;
  if Cell >= 12 then Gap := 1;

  X0 := Left;
  Y0 := Top;
  for I := 0 to 999 do
    begin
      R := S.BoardFailStep(I);
      K := I mod Cols;
      if R < 0 then
        Box(C, X0 + K * Cell + Gap, Y0 + (I div Cols) * Cell + Gap,
          X0 + (K + 1) * Cell - Gap, Y0 + (I div Cols + 1) * Cell - Gap, C_(224, 221, 214))
      else
        Box(C, X0 + K * Cell + Gap, Y0 + (I div Cols) * Cell + Gap,
          X0 + (K + 1) * Cell - Gap, Y0 + (I div Cols + 1) * Cell - Gap, CStep[R]);
    end;

  Y0 := Top + Rows * Cell + 10;
  if Y0 + 16 < H then
    begin
      for I := 0 to 4 do
        begin
          X0 := 16 + I * ((W - 40) div 5);
          Box(C, X0, Y0, X0 + 8, Y0 + 8, CStep[I]);
          Say(C, X0 + 11, Y0 - 2, S.StepName(I) + ' ' + FormatFloat('0.0', S.StepYield(I) * 100),
            7, CMuted);
        end;
    end;
end;

procedure TYieldForm.DrawSteps(const C: TCanvas; const W, H: Integer);
var
  S: TYieldScene;
  I, Y, BarW, Fill, MaxY, MinY: Integer;
  Pct, LoF, HiF: Double;
begin
  Box(C, 0, 0, W, H, CCard);
  S := FScene;
  BarW := W - 100;

  Say(C, 14, 6, '五根柱子', 9, CInk, True);
  Say(C, 14, 24, '纵轴从 96% 起，否则五根柱子一样长，看不出差别', 7, CMuted);

  MinY := 96;
  MaxY := 100;
  Y := 46;
  for I := 0 to 4 do
    begin
      Pct := S.StepYield(I) * 100;
      Say(C, 14, Y, S.StepName(I), 8, CInk);
      SayNum(C, W - 14, Y, FormatFloat('0.0', Pct) + '%', 8,
        IfThenColor(I = S.BoostIndex, CGreen, CInk), I = S.BoostIndex);
      Box(C, 14, Y + 16, 14 + BarW, Y + 25, C_(238, 234, 226));
      LoF := (Pct - MinY) / (MaxY - MinY);
      HiF := (100 - MinY) / (MaxY - MinY);
      Fill := Round(BarW * (LoF / Max(0.001, HiF)));
      Box(C, 14, Y + 16, 14 + Max(2, Fill), Y + 25, CStep[I]);
      Seg(C, 14 + BarW, Y + 14, 14 + BarW, Y + 27, CRule);
      Inc(Y, 42);
    end;

  Inc(Y, 4);
  Seg(C, 14, Y, W - 14, Y, CRule);
  Inc(Y, 8);
  Say(C, 14, Y, '乘起来', 9, CInk, True);
  SayNum(C, W - 14, Y - 2, FormatFloat('0.00', S.LineYield * 100) + '%', 15, CRed, True);
  Inc(Y, 26);
  Say(C, 14, Y, Format('＝ 1000 块里 %d 块出货', [S.ShippedCount]), 8, CMuted);

  Inc(Y, 26);
  Seg(C, 14, Y, W - 14, Y, CRule);
  Inc(Y, 8);
  Say(C, 14, Y, '加 1 点的真实回报', 9, CInk, True);
  Inc(Y, 20);
  for I := 0 to 4 do
    begin
      Say(C, 14, Y, S.StepName(I), 7, CMuted);
      SayNum(C, W - 14, Y, Format('+%.2f 块', [S.GainBoards(I)]), 7, CInk);
      Inc(Y, 15);
      if Y > H - 40 then Break;
    end;

  if Y + 34 < H then
    begin
      Inc(Y, 10);
      Say(C, 14, Y, Format('要 98%% 整线，每步得 %.2f%%。', [S.NeededPerStep * 100]), 8, CInk, True);
      Inc(Y, 18);
      Say(C, 14, Y, '短板论在这儿不成立：五步是乘法，', 8, CMuted);
      Inc(Y, 15);
      Say(C, 14, Y, '抬一步只多 9 块，抬五步才回到 98。', 8, CMuted);
    end;
end;

procedure TYieldForm.DrawFault(const C: TCanvas; const W, H: Integer;
  const AMsg: string);
begin
  Box(C, 0, 0, W, H, CCard);
  Say(C, 12, 14, '面板绘制失败', 11, CRed, True);
  Say(C, 12, 38, AMsg, 9, CInk);
end;

procedure TYieldForm.PaintPhotoPaint(Sender: TObject);
begin
  try
    DrawGrid(PaintPhoto.Canvas, PaintPhoto.ClientWidth, PaintPhoto.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintPhoto.Canvas, PaintPhoto.ClientWidth,
        PaintPhoto.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TYieldForm.PaintCheckPaint(Sender: TObject);
begin
  try
    DrawSteps(PaintCheck.Canvas, PaintCheck.ClientWidth, PaintCheck.ClientHeight);
  except
    on E: Exception do
      DrawFault(PaintCheck.Canvas, PaintCheck.ClientWidth,
        PaintCheck.ClientHeight, E.ClassName + ': ' + E.Message);
  end;
end;

procedure TYieldForm.ComboPickChange(Sender: TObject);
begin
  FScene.SetBoost(ComboPick.ItemIndex - 1);
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  if FScene.BoostIndex < 0 then
    UpdateStatus('现状：五步相乘 92.4%，一千块废 76 块')
  else
    UpdateStatus(Format('%s +1 点：整线 %.2f%%，多救 %.1f 块',
      [FScene.StepName(FScene.BoostIndex), FScene.LineYield * 100,
       FScene.GainBoards(FScene.BoostIndex)]));
end;

procedure TYieldForm.BtnExportClick(Sender: TObject);
var
  L: TStringList;
  I: Integer;
  Fn: string;
begin
  Fn := DemoOutFile('yield', '.csv');
  L := TStringList.Create;
  try
    L.Add('step,base_pct,current_pct,fail_boards,gain_if_plus1');
    for I := 0 to 4 do
      L.Add(Format('%s,%.3f,%.3f,%d,%.2f', [FScene.StepName(I), FScene.StepBase(I) * 100,
        FScene.StepYield(I) * 100, FScene.FailCountAt(I), FScene.GainBoards(I)]));
    L.Add(Format('line,%.4f,%.4f,%d,', [FScene.LineBase * 100, FScene.LineYield * 100,
      FScene.ScrapCount]));
    L.SaveToFile(Fn, TEncoding.UTF8);
  finally
    L.Free;
  end;
  UpdateStatus('已导出 ' + ExtractFileName(Fn));
end;

procedure TYieldForm.BtnAboutClick(Sender: TObject);
var
  S: TYieldScene;
  I: Integer;
  Txt: string;
begin
  S := FScene;
  Txt := '';
  for I := 0 to 4 do
    Txt := Txt + Format('%s %.1f%%%s', [S.StepName(I), S.StepBase(I) * 100,
      IfThenStr(I = 4, '。', ' / ')]);
  ShowMessage('演示 345 ／ 良率级联：五道工序 ' + Txt
    + sLineBreak + sLineBreak
    + Format('每一步都在 97.9%% 以上，没有人会觉得这条线有问题。'
      + '但整线是乘积：%.4f，一千块板出 %d 块，废 %d 块。',
      [S.LineBase, S.ShippedCount, S.ScrapCount])
    + sLineBreak + sLineBreak
    + Format('给任意一步加 1 个点，整线只涨 %.2f 个点、约 %.0f 块。'
      + '第一步加 1 点更少（%.1f 块），因为它本来就 99.2%%。',
      [S.GainPct(2), S.GainBoards(2), S.GainBoards(0)])
    + sLineBreak + sLineBreak
    + Format('要 98%% 整线，每步得上到 %.2f%%。这不是"抓短板"，'
      + '这是五根绳子同时收 —— 只收最松那根，长度由第二松的决定。',
      [S.NeededPerStep * 100]));
end;

procedure TYieldForm.BtnCloseClick(Sender: TObject);
begin
  Close;
end;

function TYieldForm.SavePreview(const AFileName: string): Boolean;
var
  Bmp: TBitmap;
  Png: TPngImage;
begin
  Result := False;
  Bmp := TBitmap.Create;
  Png := TPngImage.Create;
  try
    Bmp.Width := Max(520, PaintPhoto.ClientWidth);
    Bmp.Height := Max(400, PaintPhoto.ClientHeight);
    DrawGrid(Bmp.Canvas, Bmp.Width, Bmp.Height);
    Png.Assign(Bmp);
    ForceDirectories(ExtractFilePath(AFileName));
    Png.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    Png.Free;
    Bmp.Free;
  end;
end;

function TYieldForm.SaveWindow(const AFileName: string): Boolean;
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

function TYieldForm.ReportText: string;
begin
  if FFatal <> '' then
    Result := 'FAIL  prepare  ' + FFatal + sLineBreak + FScene.Report
  else
    Result := FScene.Report;
end;

function TYieldForm.FaultCount: Integer;
begin
  Result := FScene.FailCount;
  if FFatal <> '' then Result := Result + 1;
  if ReportText = '' then Result := 1;
end;

procedure TYieldForm.ForceRender;
begin
  Layout;
  UpdateKpi;
  PaintPhoto.Invalidate;
  PaintCheck.Invalidate;
  PaintPhoto.Update;
  PaintCheck.Update;
end;

end.
