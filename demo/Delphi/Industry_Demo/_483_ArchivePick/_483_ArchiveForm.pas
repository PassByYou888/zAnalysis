unit _483_ArchiveForm;

{

  478 - the window.

  The measurement is TScratchScene's; the pipe is TArchiveStage's.  This unit is the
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
  _483_ArchiveStage;

type
  TArchiveForm = class(TForm)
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
    FStage: TArchiveStage;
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
  DemoForm: TArchiveForm;

const
  DemoOutFolder = '_483_ArchivePick';

implementation

{$R *.dfm}

const
  ColInk = $00FAF0EB;
  ColFaint = $00C4B0A3;
  { cold blue: the page behind the window is a back light, not a warm bench }
  ColAccent = $00FFB45F;
  ColPanel = $00130F1A;
  ColRule = $002F394A;

procedure TArchiveForm.AddCheck(const AName: string; const AOk: Boolean;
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

procedure TArchiveForm.DoLayout;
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

procedure TArchiveForm.LayoutKpi;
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

procedure TArchiveForm.FitContent;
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
  BH := Round(BW * ArchiveDesignH / ArchiveDesignW);
  if BH > AvailH then
    begin
      BH := AvailH;
      BW := Round(BH * ArchiveDesignW / ArchiveDesignH);
    end;
  pbContent.Left := 12 + (AvailW - BW) div 2;
  pbContent.Top := 12 + (AvailH - BH) div 2;
  pbContent.Width := BW;
  pbContent.Height := BH;
end;

procedure TArchiveForm.RefreshKpi;
var
  K: TArchiveKpi;
begin
  K := FStage.Kpi;
  lblK1Cap.Caption := '档案偏倚';
  if K.BiasArc >= 0 then
      lblK1Val.Caption := '+' + Format('%.2f 级', [K.BiasArc])
  else
      lblK1Val.Caption := Format('%.2f 级', [K.BiasArc]);
  lblK2Cap.Caption := '档案规则';
  lblK2Val.Caption := K.Verdict;
  lblK3Cap.Caption := '档案放行 · 均值放行';
  lblK3Val.Caption := Format('%d · %d 片', [K.ArcOk, K.MeanOk]);
  lblK4Cap.Caption := '被放走的片';
  lblK4Val.Caption := Format('%d 片', [K.Escape]);
  lblK5Cap.Caption := '退回片 档案 · 均值 · 客户';
  lblK5Val.Caption := Format('%.2f · %.2f · %.2f',
    [K.RetArc, K.RetMean, K.RetCust]);
end;
procedure TArchiveForm.ApplyPage;
var
  I: Integer;
begin
  if FStage = nil then
      Exit;
  FUpdating := True;
  for I := 0 to lstPages.Items.Count - 1 do
      lstPages.Items[I] := Format('%d   %s', [I + 1, ArchivePageNames[I]]);
  if lstPages.Items.Count = ArchivePageCountWin then
      lstPages.ItemIndex := FStage.Page;
  FUpdating := False;

  FStage.Layout(pbContent.Width, pbContent.Height);
  pbContent.Invalidate;
  lblSub.Caption := Format('第 %d/%d 页 · %s · 重排 %.0f ms',
    [FStage.Page + 1, ArchivePageCountWin, ArchivePageNames[FStage.Page],
     FStage.PageMs]);
end;

procedure TArchiveForm.pbContentPaint(Sender: TObject);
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

procedure TArchiveForm.FormResize(Sender: TObject);
begin
  if FUpdating then
      Exit;
  DoLayout;
  if (FStage <> nil) and (pbContent.Width > 64) and (pbContent.Height > 64) then
      ApplyPage;
end;

procedure TArchiveForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if FStage = nil then
      Exit;
  case Key of
    VK_UP, VK_LEFT: SetPage((FStage.Page + ArchivePageCountWin - 1) mod
      ArchivePageCountWin);
    VK_DOWN, VK_RIGHT: SetPage((FStage.Page + 1) mod ArchivePageCountWin);
    Ord('1') .. Ord('4'): SetPage(Key - Ord('1'));
  end;
end;

procedure TArchiveForm.lstPagesClick(Sender: TObject);
begin
  if FUpdating then
      Exit;
  if lstPages.ItemIndex >= 0 then
      SetPage(lstPages.ItemIndex);
end;

procedure TArchiveForm.lstPagesDrawItem(Control: TWinControl; Index: Integer;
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

procedure TArchiveForm.SetPage(const AIndex: Integer);
begin
  if FStage = nil then
      Exit;
  FStage.SetPage(AIndex);
  ApplyPage;
end;

procedure TArchiveForm.btnSavePageClick(Sender: TObject);
var
  F: string;
begin
  if FStage = nil then
      Exit;
  F := DemoOutFile(Format('page%d', [FStage.Page + 1]), '.png');
  FStage.SavePage(F);
  lblStatus.Caption := '已存 ' + F;
end;

procedure TArchiveForm.SaveAllPages;
var
  I: Integer;
begin
  for I := 0 to ArchivePageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      FStage.SavePage(DemoOutFile(Format('page%d', [I + 1]), '.png'));
    end;
  FStage.SetPage(0);
  ApplyPage;
end;

procedure TArchiveForm.btnSaveAllClick(Sender: TObject);
begin
  if FStage = nil then
      Exit;
  SaveAllPages;
  lblStatus.Caption := Format('六页已存到 %s（每页 %dx%d）',
    [ExcludeTrailingPathDelimiter(FOutDir), FStage.Bitmap.Width,
     FStage.Bitmap.Height]);
end;

procedure TArchiveForm.btnAboutClick(Sender: TObject);
var
  K: TArchiveKpi;
  AText: string;
  Dlg: TForm;
begin
  K := FStage.Kpi;
  AText :=
    '483 一片三个数，档案只留了一个' + sLineBreak +
    '三台站各测一次，MES 档案规则取最小值。' + sLineBreak + sLineBreak +
    Format('档案相对真值的偏倚：%.2f 级（三台站各自的偏倚都在 %.2f 以内）。',
      [K.BiasArc, K.InstB]) + sLineBreak +
    Format('档案放行 %d 片，按均值只该放 %d 片。', [K.ArcOk, K.MeanOk]) +
    sLineBreak +
    Format('结论：%s；%d 片档案放行而均值判退。', [K.Verdict, K.Escape]) +
    sLineBreak +
    Format('取最大则少放 %d 片，全是好片。', [K.Kill]) + sLineBreak +
    Format('退回片：档案 %.2f 放行，均值 %.2f 判退，客户测 %.2f。',
      [K.RetArc, K.RetMean, K.RetCust]) +
    sLineBreak + sLineBreak +
    '六页：总览 / 一片 / 规则 / 台站 / 后果 / 出口。' + sLineBreak +
    '翻页：点右栏页名、按 1-6、或按方向键。' + sLineBreak + sLineBreak +
    '不敢承诺：24 片是合成的，三台站的偏倚与 sigma 是设定值；';
  AText := AText +
    '0.85 sigma 那个数只在独立同分布下成立；只算了一个批，没有跨批漂移。';
  Dlg := CreateMessageDialog(AText, mtInformation, [mbOK], mbOK);
  try
    Dlg.Caption := '关于 483 档案只留一个数';
    Dlg.ShowModal;
  finally
    Dlg.Free;
  end;
end;

function TArchiveForm.Shot(const AFile: string): Boolean;
var
  Bmp: TBitmap;
  DC: HDC;
  Org: TPoint;
  Jpg: TJPEGImage;
  Sx, Sy, V, Seen: Integer;
  Col: TColor;
  First: Integer;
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

  Org.X := 0;
  Org.Y := 0;
  Winapi.Windows.ClientToScreen(Handle, Org);

  Bmp := TBitmap.Create;
  try
    Bmp.PixelFormat := pf24bit;
    Bmp.Width := ClientWidth;
    Bmp.Height := ClientHeight;

    { VCL does not answer WM_PRINTCLIENT, so asking the form to paint itself
      yields a blank bitmap.  Instead the window is lifted for the length of one
      screen blit and put back afterwards: the operator may be working in
      another window during a self test, and without this the "ui" shot is a
      picture of their desktop }
    SetWindowPos(Handle, HWND_TOPMOST, 0, 0, 0, 0,
      SWP_NOMOVE or SWP_NOSIZE or SWP_NOACTIVATE);
    BringWindowToTop(Handle);
    SetForegroundWindow(Handle);
    RedrawWindow(Handle, nil, 0,
      RDW_INVALIDATE or RDW_UPDATENOW or RDW_ALLCHILDREN);
    Application.ProcessMessages;
    Sleep(180);
    Application.ProcessMessages;

    DC := GetDC(0);
    try
      Result := BitBlt(Bmp.Canvas.Handle, 0, 0, ClientWidth, ClientHeight,
        DC, Org.X, Org.Y, SRCCOPY);
    finally
      ReleaseDC(0, DC);
    end;
    SetWindowPos(Handle, HWND_NOTOPMOST, 0, 0, 0, 0,
      SWP_NOMOVE or SWP_NOSIZE or SWP_NOACTIVATE);

    { a flat picture means the window never reached the screen: fail the check
      rather than saving a photo of somebody's desktop as the ui shot }
    Seen := 0;
    First := -1;
    for Sy := 0 to 11 do
      for Sx := 0 to 11 do
        begin
          Col := Bmp.Canvas.Pixels[Sx * (ClientWidth - 1) div 11,
            Sy * (ClientHeight - 1) div 11];
          V := ColorToRGB(Col);
          if First < 0 then
              First := V
          else if V <> First then
              Inc(Seen);
        end;
    if Result and (Seen < 3) then
        Result := False;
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

procedure TArchiveForm.RunSelfTest;
var
  I, Fail0: Integer;
  K: TArchiveKpi;
  F, Csv: string;
  Guard: TStringList;
begin
  Fail0 := FFail;
  K := FStage.Kpi;

  Csv := DemoOutFile('parts', '.csv');
  FStage.SaveCsv(Csv);

  AddCheck('parts', K.Parts = 24, Format('%d parts, three stations each', [K.Parts]));
  AddCheck('arc-ok', (K.ArcOk >= 15) and (K.ArcOk <= 22),
    Format('the minimum rule lets %d parts through', [K.ArcOk]));
  AddCheck('mean-ok', (K.MeanOk >= 11) and (K.MeanOk <= 19),
    Format('the mean rule lets %d through', [K.MeanOk]));
  AddCheck('arc-below-mean', K.ArcOk > K.MeanOk,
    Format('%d against %d', [K.ArcOk, K.MeanOk]));
  AddCheck('bias-arc', (K.BiasArc < -0.05) and (K.BiasArc > -0.40),
    Format('the archived number sits %.2f levels under the part', [K.BiasArc]));
  AddCheck('bias-mean', (K.BiasMean > -0.08) and (K.BiasMean < 0.10),
    Format('the mean sits %s', [Format('%.2f', [K.BiasMean])]));
  AddCheck('stations', (K.InstB < 0.12) and (K.InstS < 0.30),
    Format('every station inside %.2f bias and %.2f sigma', [K.InstB, K.InstS]));
  AddCheck('escape', (K.Escape >= 3) and (K.Escape <= 10),
    Format('%d parts released by the archive and rejected by the mean',
      [K.Escape]));
  AddCheck('escape-under-arc', K.Escape < K.ArcOk,
    'an escape is a part of the released set, not all of it');
  AddCheck('kill', (K.Kill >= 2) and (K.Kill <= 12),
    Format('the maximum rule throws away %d good parts', [K.Kill]));
  AddCheck('ret-arc', Abs(K.RetArc - 2.98) < 0.005,
    Format('the returned part is archived at %.2f', [K.RetArc]));
  AddCheck('ret-mean', Abs(K.RetMean - 3.24) < 0.005,
    Format('its three readings average %.2f', [K.RetMean]));
  AddCheck('ret-escape', (K.RetArc <= 3.20) and (K.RetMean > 3.20),
    Format('%.2f passes, %.2f fails', [K.RetArc, K.RetMean]));
  AddCheck('ret-cust', Abs(K.RetCust - 3.55) < 0.005,
    Format('the customer measured %.2f', [K.RetCust]));
  AddCheck('verdict', K.Verdict = 'ARCHIVE-OPENS', K.Verdict);
  AddCheck('csv', FileExists(Csv), Csv);
  AddCheck('scene-check', Pos('TOTAL_FAIL=0', FStage.Report) > 0,
    'the scene''s own checks');

  for I := 0 to ArchivePageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);
      AddCheck('page' + IntToStr(I + 1), FileExists(F) and
        (FStage.Bitmap.Width = pbContent.Width) and
        (FStage.Bitmap.Height = pbContent.Height),
        Format('%dx%d %s', [FStage.Bitmap.Width, FStage.Bitmap.Height,
          ArchivePageNames[I]]));
    end;
  AddCheck('frame', (FStage.PageMs > 0) and (FStage.PageMs < 900),
    Format('%.0f ms to raster one page', [FStage.PageMs]));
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
procedure TArchiveForm.ReleaseHeavy;
begin
  FreeAndNil(FStage);
end;

procedure TArchiveForm.Boot(const APageArg, AOutDir: string;
  const ASelfTest: Boolean);
var
  P, I: Integer;
begin
  FOutDir := AOutDir;
  DemoEnsureDir(FOutDir);

  FStage := TArchiveStage.Create;
  RefreshKpi;

  FUpdating := True;
  lstPages.Items.Clear;
  for I := 0 to ArchivePageCountWin - 1 do
      lstPages.Items.Add(Format('%d   %s', [I + 1, ArchivePageNames[I]]));
  FUpdating := False;

  P := StrToIntDef(APageArg, 1) - 1;
  if (P < 0) or (P >= ArchivePageCountWin) then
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

procedure TArchiveForm.FormCreate(Sender: TObject);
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

  lblTitle.Caption := '483  一片三个数，档案只留了一个';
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

  lblRailCap.Caption := '六页';
  lblRailCap.Font.Size := 9;
  lblRailCap.Font.Color := ColFaint;

  lstPages.Color := ColPanel;
  lstPages.Font.Size := 11;
  lstPages.Font.Color := ColInk;
  lstPages.ItemHeight := 40;
  lstPages.BorderStyle := bsNone;
  lstPages.IntegralHeight := False;

  btnSavePage.Caption := '存本页 PNG';
  btnSaveAll.Caption := '存六页 PNG';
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

procedure TArchiveForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
  FreeAndNil(FChecks);
end;

end.
