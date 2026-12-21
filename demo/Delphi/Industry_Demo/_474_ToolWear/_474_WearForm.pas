unit _474_WearForm;

{

  474 - the window.

  The measurement is TWearScene's; the pipe is TWearStage's.  This unit is the
  human part: a title band, five measured vitals, a page rail down the right
  edge, the page itself in one paint box, and the exports in a status bar.

  The layout follows 465 on purpose - same rail, same band, same bottom bar -
  so a reader moving between the visual demos does not have to relearn the
  window.  What changes is the palette: this one is a cold blue, because the
  light in the picture behind it is a back light.

  Every Chinese caption is set here at run time; the .dfm carries only geometry
  and English placeholders, so the form file stays pure ASCII and diffable.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Math, System.StrUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ExtCtrls,
  Vcl.Imaging.jpeg,
  Z.Core, Z.MemoryRaster,
  LearnDemo.VclHost,
  _474_WearStage;

type
  TWearForm = class(TForm)
    pnlHead: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    pnlKpi: TPanel;
    lblK1Cap: TLabel;
    lblK1Val: TLabel;
    lblK2Cap: TLabel;
    lblK2Val: TLabel;
    lblK3Cap: TLabel;
    lblK3Val: TLabel;
    lblK4Cap: TLabel;
    lblK4Val: TLabel;
    lblK5Cap: TLabel;
    lblK5Val: TLabel;
    pnlRail: TPanel;
    lblRailCap: TLabel;
    lstPages: TListBox;
    pnlBody: TPanel;
    pbContent: TPaintBox;
    pnlFoot: TPanel;
    btnSavePage: TButton;
    btnSaveAll: TButton;
    btnAbout: TButton;
    lblStatus: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure pbContentPaint(Sender: TObject);
    procedure lstPagesClick(Sender: TObject);
    procedure lstPagesDrawItem(Control: TWinControl; Index: Integer;
      ARect: TRect; State: TOwnerDrawState);
    procedure btnSavePageClick(Sender: TObject);
    procedure btnSaveAllClick(Sender: TObject);
    procedure btnAboutClick(Sender: TObject);
  private
    FStage: TWearStage;
    FOutDir: string;
    FChecks: TStringList;
    FFail: Integer;
    FUpdating: Boolean;
    procedure DoLayout;
    procedure LayoutKpi;
    procedure FitContent;
    procedure ApplyPage;
    procedure SetPage(const AIndex: Integer);
    procedure RefreshKpi;
    procedure AddCheck(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure RunSelfTest;
    procedure SaveAllPages;
  public
    { the scene's rasters must be freed while Z.Core's pool is still alive }
    procedure ReleaseHeavy;
    function Shot(const AFile: string): Boolean;
    procedure Boot(const APageArg, AOutDir: string; const ASelfTest: Boolean);
  end;

var
  DemoForm: TWearForm;

const
  DemoOutFolder = '_474_ToolWear';

implementation

{$R *.dfm}

const
  ColInk = $00FAF0EB;
  ColFaint = $00C4B0A3;
  { cold blue: the page behind the window is a back light, not a warm bench }
  ColAccent = $00FFB45F;
  ColPanel = $00130F1A;
  ColRule = $002F394A;

procedure TWearForm.AddCheck(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
      FChecks.Add('PASS  ' + AName.PadRight(22) + ADetail)
  else
    begin
      FChecks.Add('FAIL  ' + AName.PadRight(22) + ADetail);
      Inc(FFail);
    end;
end;

procedure TWearForm.DoLayout;
var
  HeadH, KpiH, FootH, RailW, BodyTop, BodyH: Integer;
begin
  HeadH := 96;
  KpiH := 84;
  FootH := 64;
  RailW := 150;
  BodyTop := HeadH + KpiH;
  BodyH := ClientHeight - BodyTop - FootH;
  if BodyH < 80 then
      BodyH := 80;

  pnlHead.SetBounds(0, 0, ClientWidth, HeadH);
  pnlKpi.SetBounds(0, HeadH, ClientWidth, KpiH);
  pnlFoot.SetBounds(0, ClientHeight - FootH, ClientWidth, FootH);
  pnlRail.SetBounds(ClientWidth - RailW, BodyTop, RailW, BodyH);
  pnlBody.SetBounds(0, BodyTop, ClientWidth - RailW, BodyH);

  lblRailCap.SetBounds(16, 12, RailW - 28, 18);
  lstPages.SetBounds(10, 36, RailW - 20, BodyH - 46);

  lblStatus.SetBounds(472, 22, ClientWidth - 492, 20);

  LayoutKpi;
  FitContent;
end;

procedure TWearForm.LayoutKpi;
var
  I, CW, X: Integer;
  Caps, Vals: array [0 .. 4] of TLabel;
begin
  Caps[0] := lblK1Cap;
  Caps[1] := lblK2Cap;
  Caps[2] := lblK3Cap;
  Caps[3] := lblK4Cap;
  Caps[4] := lblK5Cap;
  Vals[0] := lblK1Val;
  Vals[1] := lblK2Val;
  Vals[2] := lblK3Val;
  Vals[3] := lblK4Val;
  Vals[4] := lblK5Val;

  CW := (pnlKpi.ClientWidth - 32) div 5;
  for I := 0 to 4 do
    begin
      X := 16 + I * CW;
      Caps[I].SetBounds(X, 14, CW - 12, 18);
      Vals[I].SetBounds(X, 36, CW - 12, 30);
    end;
end;

procedure TWearForm.FitContent;
var
  AvailW, AvailH, BW, BH: Integer;
begin
  { the pages are composed at 1440x690; the box keeps that aspect and takes the
    full width so no letterbox band is wasted and nothing is cropped }
  AvailW := pnlBody.ClientWidth - 24;
  AvailH := pnlBody.ClientHeight - 24;
  if (AvailW < 64) or (AvailH < 64) then
      Exit;
  BW := AvailW;
  BH := Round(BW * WearDesignH / WearDesignW);
  if BH > AvailH then
    begin
      BH := AvailH;
      BW := Round(BH * WearDesignW / WearDesignH);
    end;
  pbContent.Left := 12 + (AvailW - BW) div 2;
  pbContent.Top := 12 + (AvailH - BH) div 2;
  pbContent.Width := BW;
  pbContent.Height := BH;
end;

procedure TWearForm.RefreshKpi;
var
  K: TWearKpi;
begin
  K := FStage.Kpi;
  lblK1Cap.Caption := '第 6 次巡检 · VB';
  lblK1Val.Caption := Format('%.3f mm', [K.VB]);
  lblK2Cap.Caption := '峰值（缺口）';
  lblK2Val.Caption := Format('%.3f mm', [K.VBMax]);
  lblK3Cap.Caption := '量值误差';
  lblK3Val.Caption := Format('%.0f µm', [K.ErrUm]);
  lblK4Cap.Caption := '磨损速率 · 预测寿命';
  lblK4Val.Caption := Format('%.4f mm/min · %.1f min', [K.Rate, K.Life]);
  lblK5Cap.Caption := '判定 · 单帧';
  lblK5Val.Caption := Format('%s  %.0f ms', [K.Verdict, K.FrameMs]);
end;
procedure TWearForm.ApplyPage;
var
  I: Integer;
begin
  if FStage = nil then
      Exit;
  FUpdating := True;
  for I := 0 to lstPages.Items.Count - 1 do
      lstPages.Items[I] := Format('%d   %s', [I + 1, WearPageNames[I]]);
  if lstPages.Items.Count = WearPageCountWin then
      lstPages.ItemIndex := FStage.Page;
  FUpdating := False;

  FStage.Layout(pbContent.Width, pbContent.Height);
  pbContent.Invalidate;
  lblSub.Caption := Format('第 %d/%d 页 · %s · 重排 %.0f ms',
    [FStage.Page + 1, WearPageCountWin, WearPageNames[FStage.Page],
     FStage.PageMs]);
end;

procedure TWearForm.pbContentPaint(Sender: TObject);
begin
  if (FStage = nil) or (FStage.Bitmap = nil) then
      Exit;
  if FStage.Bitmap.Width < 2 then
      Exit;
  BitBlt(pbContent.Canvas.Handle, 0, 0, FStage.Bitmap.Width,
    FStage.Bitmap.Height, FStage.Bitmap.Canvas.Handle, 0, 0, SRCCOPY);
  { the page background is the same black as the window, so without a hairline
    the page has no visible edge where it floats in the body }
  pbContent.Canvas.Brush.Style := bsClear;
  pbContent.Canvas.Brush.Color := ColRule;
  pbContent.Canvas.FrameRect(Rect(0, 0, pbContent.Width, pbContent.Height));
  pbContent.Canvas.Brush.Style := bsSolid;
end;

procedure TWearForm.FormResize(Sender: TObject);
begin
  if FUpdating then
      Exit;
  DoLayout;
  if (FStage <> nil) and (pbContent.Width > 64) and (pbContent.Height > 64) then
      ApplyPage;
end;

procedure TWearForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if FStage = nil then
      Exit;
  case Key of
    VK_UP, VK_LEFT: SetPage((FStage.Page + WearPageCountWin - 1) mod
      WearPageCountWin);
    VK_DOWN, VK_RIGHT: SetPage((FStage.Page + 1) mod WearPageCountWin);
    Ord('1') .. Ord('4'): SetPage(Key - Ord('1'));
  end;
end;

procedure TWearForm.lstPagesClick(Sender: TObject);
begin
  if FUpdating then
      Exit;
  if lstPages.ItemIndex >= 0 then
      SetPage(lstPages.ItemIndex);
end;

procedure TWearForm.lstPagesDrawItem(Control: TWinControl; Index: Integer;
  ARect: TRect; State: TOwnerDrawState);
var
  C: TCanvas;
  Sel: Boolean;
  T: string;
begin
  { the default selection bar is the system blue, which lights up like a
    foreign object on a dark bench; the rows are drawn here instead }
  C := lstPages.Canvas;
  Sel := Index = lstPages.ItemIndex;
  C.Brush.Color := ColPanel;
  C.FillRect(ARect);
  if Sel then
    begin
      C.Brush.Color := $00201A2A;
      C.FillRect(ARect);
      C.Brush.Color := ColAccent;
      C.FillRect(Rect(ARect.Left, ARect.Top + 4, ARect.Left + 3,
        ARect.Bottom - 4));
    end;
  T := lstPages.Items[Index];
  C.Font.Assign(lstPages.Font);
  if Sel then
    begin
      C.Font.Style := [fsBold];
      C.Font.Color := ColAccent;
    end
  else
      C.Font.Color := ColInk;
  C.Brush.Style := bsClear;
  C.TextOut(ARect.Left + 12, ARect.Top + (ARect.Height - C.TextHeight('Ag'))
    div 2, T);
  C.Brush.Style := bsSolid;
end;

procedure TWearForm.SetPage(const AIndex: Integer);
begin
  if FStage = nil then
      Exit;
  FStage.SetPage(AIndex);
  ApplyPage;
end;

procedure TWearForm.btnSavePageClick(Sender: TObject);
var
  F: string;
begin
  if FStage = nil then
      Exit;
  F := DemoOutFile(Format('page%d', [FStage.Page + 1]), '.png');
  FStage.SavePage(F);
  lblStatus.Caption := '已存 ' + F;
end;

procedure TWearForm.SaveAllPages;
var
  I: Integer;
begin
  for I := 0 to WearPageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      FStage.SavePage(DemoOutFile(Format('page%d', [I + 1]), '.png'));
    end;
  FStage.SetPage(0);
  ApplyPage;
end;

procedure TWearForm.btnSaveAllClick(Sender: TObject);
begin
  if FStage = nil then
      Exit;
  SaveAllPages;
  lblStatus.Caption := Format('四页已存到 %s（每页 %dx%d）',
    [ExcludeTrailingPathDelimiter(FOutDir), FStage.Bitmap.Width,
     FStage.Bitmap.Height]);
end;

procedure TWearForm.btnAboutClick(Sender: TObject);
var
  K: TWearKpi;
  AText: string;
  Dlg: TForm;
begin
  K := FStage.Kpi;
  AText :=
    '474 刀具后刀面磨损：把一张显微图变成一个换刀时刻' + sLineBreak +
    '970 像素宽的刃口，3.2 µm/px，逐列量下磨损带。' + sLineBreak + sLineBreak +
    Format('第 6 次巡检 VB %.3f mm，峰值 %.3f mm。', [K.VB, K.VBMax]) + sLineBreak +
    Format('速率 %.4f mm/min，预测 %.1f min 到 0.30。', [K.Rate, K.Life]) +
    sLineBreak + sLineBreak +
    '三页：刃口 / 沿刃长 / 寿命。' + sLineBreak +
    '翻页：点右栏页名、按 1-3、或按 ↑↓←→。' + sLineBreak + sLineBreak +
    '不敢承诺：合成图没有积屑瘤、崩口和涂层剥落；' +
    '真实刃口要配侧光和多次复拍，单张灰度带的绝对值只能同刀同光比较。';  Dlg := CreateMessageDialog(AText, mtInformation, [mbOK], mbOK);
  try
    Dlg.Caption := '关于 474 刀具磨损';
    Dlg.ShowModal;
  finally
    Dlg.Free;
  end;
end;

function TWearForm.Shot(const AFile: string): Boolean;
var
  Bmp: TBitmap;
  DC: HDC;
  Org: TPoint;
  Jpg: TJPEGImage;
begin
  Result := False;
  if not Visible then
      Exit;
  BringWindowToTop(Handle);
  SetForegroundWindow(Handle);
  Repaint;
  Update;
  Application.ProcessMessages;
  Sleep(120);
  Application.ProcessMessages;

  { screen blit, not PrintWindow: PrintWindow returns the composed window with
    the frame offset baked in and leaves a strip of desktop on the right }
  Org.X := 0;
  Org.Y := 0;
  Winapi.Windows.ClientToScreen(Handle, Org);

  Bmp := TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;
    DC := GetDC(0);
    try
      Result := BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight,
        DC, Org.X, Org.Y, SRCCOPY);
    finally
      ReleaseDC(0, DC);
    end;
    if Result then
      begin
        DemoEnsureDir(ExtractFilePath(AFile));
        Jpg := TJPEGImage.Create;
        try
          Jpg.CompressionQuality := 90;
          Jpg.Assign(Bmp);
          Jpg.SaveToFile(AFile);
        finally
          Jpg.Free;
        end;
        Result := FileExists(AFile);
      end;
  finally
    Bmp.Free;
  end;
end;

procedure TWearForm.RunSelfTest;
var
  I, Fail0: Integer;
  K: TWearKpi;
  F, Csv: string;
  Guard: TStringList;
begin
  Fail0 := FFail;
  K := FStage.Kpi;

  Csv := DemoOutFile('wear', '.csv');
  FStage.SaveCsv(Csv);

  AddCheck('cycles', K.Cycles = 6, Format('%d inspections', [K.Cycles]));
  AddCheck('vb', (K.VB > 0.20) and (K.VB < 0.32), Format('VB %.3f mm', [K.VB]));
  AddCheck('notch', (K.VBMax > K.VB + 0.10) and (K.NotchX > 100),
    Format('peak %.3f mm at column %d', [K.VBMax, K.NotchX]));
  AddCheck('err', K.ErrUm < 12, Format('%.1f um against the generator', [K.ErrUm]));
  AddCheck('rate', (K.Rate > 0.008) and (K.Rate < 0.030), Format('%.4f mm/min',
    [K.Rate]));
  AddCheck('life', (K.Life > 8) and (K.Life < 30), Format('%.1f min to 0.30 mm',
    [K.Life]));
  AddCheck('verdict', (K.Verdict = 'RUN') or (K.Verdict = 'CHANGE') or
    (K.Verdict = 'BREAK'), K.Verdict);
  AddCheck('frame', (K.FrameMs > 0) and (K.FrameMs < 8000),
    Format('%.0f ms for six frames', [K.FrameMs]));
  AddCheck('csv', FileExists(Csv), Csv);
  AddCheck('scene-check', Pos('TOTAL_FAIL=0', FStage.Report) > 0,
    'the scene''s own checks');

  for I := 0 to WearPageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);
      AddCheck('page' + IntToStr(I + 1), FileExists(F) and
        (FStage.Bitmap.Width = pbContent.Width) and
        (FStage.Bitmap.Height = pbContent.Height),
        Format('%dx%d %s', [FStage.Bitmap.Width, FStage.Bitmap.Height,
          WearPageNames[I]]));
    end;
  FStage.SetPage(0);
  ApplyPage;

  AddCheck('ui-shot', Shot(DemoOutFile('ui', '.jpg')),
    'client area, screen blit');

  Guard := TStringList.Create;
  try
    Guard.Text := FChecks.Text;
    Guard.Add('');
    Guard.Add(FStage.Report);
    DemoWriteSelfTest(DemoOutFile('selftest', '.txt'), Guard.Text,
      DemoOutFile('preview', '.png'), DemoOutFile('ui', '.jpg'),
      ClientWidth, ClientHeight, FFail - Fail0);
  finally
    Guard.Free;
  end;
end;
procedure TWearForm.ReleaseHeavy;
begin
  FreeAndNil(FStage);
end;

procedure TWearForm.Boot(const APageArg, AOutDir: string;
  const ASelfTest: Boolean);
var
  P, I: Integer;
begin
  FOutDir := AOutDir;
  DemoEnsureDir(FOutDir);

  FStage := TWearStage.Create;
  RefreshKpi;

  FUpdating := True;
  lstPages.Items.Clear;
  for I := 0 to WearPageCountWin - 1 do
      lstPages.Items.Add(Format('%d   %s', [I + 1, WearPageNames[I]]));
  FUpdating := False;

  P := StrToIntDef(APageArg, 1) - 1;
  if (P < 0) or (P >= WearPageCountWin) then
      P := 0;
  FStage.SetPage(P);
  ApplyPage;
  ActiveControl := nil;

  if ASelfTest then
    begin
      Repaint;
      Update;
      Application.ProcessMessages;
      RunSelfTest;
      ReleaseHeavy;
      DemoFinish(0);
    end;
end;

procedure TWearForm.FormCreate(Sender: TObject);
begin
  FChecks := TStringList.Create;
  FFail := 0;
  FUpdating := True;

  Font.Name := 'Microsoft YaHei UI';
  Color := $001A120E;
  DoubleBuffered := True;

  pnlHead.Color := $001A120E;
  pnlKpi.Color := $001A120E;
  pnlBody.Color := $001A120E;
  pnlFoot.Color := ColPanel;
  pnlRail.Color := ColPanel;

  lblTitle.Caption := '474  刀具磨损：一条暗带，量到换刀那一刻';
  lblTitle.Font.Size := 18;
  lblTitle.Font.Style := [fsBold];
  lblTitle.Font.Color := ColAccent;
  lblSub.Font.Size := 10;
  lblSub.Font.Color := ColFaint;

  lblK1Cap.Font.Size := 9;
  lblK2Cap.Font.Size := 9;
  lblK3Cap.Font.Size := 9;
  lblK4Cap.Font.Size := 9;
  lblK5Cap.Font.Size := 9;
  lblK1Cap.Font.Color := ColFaint;
  lblK2Cap.Font.Color := ColFaint;
  lblK3Cap.Font.Color := ColFaint;
  lblK4Cap.Font.Color := ColFaint;
  lblK5Cap.Font.Color := ColFaint;
  lblK1Val.Font.Size := 16;
  lblK2Val.Font.Size := 16;
  lblK3Val.Font.Size := 16;
  lblK4Val.Font.Size := 16;
  lblK5Val.Font.Size := 16;
  lblK1Val.Font.Style := [fsBold];
  lblK2Val.Font.Style := [fsBold];
  lblK3Val.Font.Style := [fsBold];
  lblK4Val.Font.Style := [fsBold];
  lblK5Val.Font.Style := [fsBold];
  lblK1Val.Font.Color := ColInk;
  lblK2Val.Font.Color := ColAccent;
  lblK3Val.Font.Color := ColAccent;
  lblK4Val.Font.Color := ColAccent;
  lblK5Val.Font.Color := ColAccent;

  lblRailCap.Caption := '四页';
  lblRailCap.Font.Size := 9;
  lblRailCap.Font.Color := ColFaint;

  lstPages.Color := ColPanel;
  lstPages.Font.Size := 11;
  lstPages.Font.Color := ColInk;
  lstPages.ItemHeight := 40;
  lstPages.BorderStyle := bsNone;
  lstPages.IntegralHeight := False;

  btnSavePage.Caption := '存本页 PNG';
  btnSaveAll.Caption := '存四页 PNG';
  btnAbout.Caption := '这个演示讲什么';
  btnSavePage.Font.Size := 10;
  btnSaveAll.Font.Size := 10;
  btnAbout.Font.Size := 10;
  btnSavePage.TabStop := False;
  btnSaveAll.TabStop := False;
  btnAbout.TabStop := False;

  lblStatus.Caption := '';
  lblStatus.Font.Size := 9;
  lblStatus.Font.Color := ColFaint;

  DoLayout;
  FUpdating := False;
  ActiveControl := nil;
end;

procedure TWearForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
  FreeAndNil(FChecks);
end;

end.
