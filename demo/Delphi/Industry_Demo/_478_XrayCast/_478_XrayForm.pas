unit _478_XrayForm;

{

  478 - the window.

  The measurement is TXrayScene's; the pipe is TXrayStage's.  This unit is the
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
  _478_XrayStage;

type
  TXrayForm = class(TForm)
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
    FStage: TXrayStage;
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
  DemoForm: TXrayForm;

const
  DemoOutFolder = '_478_XrayCast';

implementation

{$R *.dfm}

const
  ColInk = $00FAF0EB;
  ColFaint = $00C4B0A3;
  { cold blue: the page behind the window is a back light, not a warm bench }
  ColAccent = $00FFB45F;
  ColPanel = $00130F1A;
  ColRule = $002F394A;

procedure TXrayForm.AddCheck(const AName: string; const AOk: Boolean;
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

procedure TXrayForm.DoLayout;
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

procedure TXrayForm.LayoutKpi;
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

procedure TXrayForm.FitContent;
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
  BH := Round(BW * XrayDesignH / XrayDesignW);
  if BH > AvailH then
    begin
      BH := AvailH;
      BW := Round(BH * XrayDesignW / XrayDesignH);
    end;
  pbContent.Left := 12 + (AvailW - BW) div 2;
  pbContent.Top := 12 + (AvailH - BH) div 2;
  pbContent.Width := BW;
  pbContent.Height := BH;
end;

procedure TXrayForm.RefreshKpi;
var
  K: TXrayKpi;
begin
  K := FStage.Kpi;
  lblK1Cap.Caption := '检出 / 指示';
  lblK1Val.Caption := Format('%d / 7', [K.Regions]);
  lblK2Cap.Caption := '可判命中';
  lblK2Val.Caption := Format('%d / 7', [K.Hits]);
  lblK3Cap.Caption := '盲区 / 类型';
  lblK3Val.Caption := Format('%d · %d/5', [K.Assoc, K.TypeOK]);
  lblK4Cap.Caption := '单阈值误判 / 等级';
  lblK4Val.Caption := Format('%d · %d/5', [K.Naive, K.LvlOK]);
  lblK5Cap.Caption := '判定 · 单帧';
  lblK5Val.Caption := Format('%s  %.0f ms', [K.Verdict, K.FrameMs]);
end;
procedure TXrayForm.ApplyPage;
var
  I: Integer;
begin
  if FStage = nil then
      Exit;
  FUpdating := True;
  for I := 0 to lstPages.Items.Count - 1 do
      lstPages.Items[I] := Format('%d   %s', [I + 1, XrayPageNames[I]]);
  if lstPages.Items.Count = XrayPageCountWin then
      lstPages.ItemIndex := FStage.Page;
  FUpdating := False;

  FStage.Layout(pbContent.Width, pbContent.Height);
  pbContent.Invalidate;
  lblSub.Caption := Format('第 %d/%d 页 · %s · 重排 %.0f ms',
    [FStage.Page + 1, XrayPageCountWin, XrayPageNames[FStage.Page],
     FStage.PageMs]);
end;

procedure TXrayForm.pbContentPaint(Sender: TObject);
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

procedure TXrayForm.FormResize(Sender: TObject);
begin
  if FUpdating then
      Exit;
  DoLayout;
  if (FStage <> nil) and (pbContent.Width > 64) and (pbContent.Height > 64) then
      ApplyPage;
end;

procedure TXrayForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if FStage = nil then
      Exit;
  case Key of
    VK_UP, VK_LEFT: SetPage((FStage.Page + XrayPageCountWin - 1) mod
      XrayPageCountWin);
    VK_DOWN, VK_RIGHT: SetPage((FStage.Page + 1) mod XrayPageCountWin);
    Ord('1') .. Ord('4'): SetPage(Key - Ord('1'));
  end;
end;

procedure TXrayForm.lstPagesClick(Sender: TObject);
begin
  if FUpdating then
      Exit;
  if lstPages.ItemIndex >= 0 then
      SetPage(lstPages.ItemIndex);
end;

procedure TXrayForm.lstPagesDrawItem(Control: TWinControl; Index: Integer;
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

procedure TXrayForm.SetPage(const AIndex: Integer);
begin
  if FStage = nil then
      Exit;
  FStage.SetPage(AIndex);
  ApplyPage;
end;

procedure TXrayForm.btnSavePageClick(Sender: TObject);
var
  F: string;
begin
  if FStage = nil then
      Exit;
  F := DemoOutFile(Format('page%d', [FStage.Page + 1]), '.png');
  FStage.SavePage(F);
  lblStatus.Caption := '已存 ' + F;
end;

procedure TXrayForm.SaveAllPages;
var
  I: Integer;
begin
  for I := 0 to XrayPageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      FStage.SavePage(DemoOutFile(Format('page%d', [I + 1]), '.png'));
    end;
  FStage.SetPage(0);
  ApplyPage;
end;

procedure TXrayForm.btnSaveAllClick(Sender: TObject);
begin
  if FStage = nil then
      Exit;
  SaveAllPages;
  lblStatus.Caption := Format('六页已存到 %s（每页 %dx%d）',
    [ExcludeTrailingPathDelimiter(FOutDir), FStage.Bitmap.Width,
     FStage.Bitmap.Height]);
end;

procedure TXrayForm.btnAboutClick(Sender: TObject);
var
  K: TXrayKpi;
  AText: string;
  Dlg: TForm;
begin
  K := FStage.Kpi;
  AText :=
    '478 铸件射线：一张底片、三种壁厚、七处指示、四条出口' + sLineBreak +
    '1040 x 540 px、0.12 mm/px，壁厚 6 / 12 / 25 mm 三档。' + sLineBreak + sLineBreak +
    Format('检出 %d 处，另有 %d 处落在可探测性下限之下，按「不可判」出队。',
      [K.Hits, K.Assoc]) +
    sLineBreak +
    Format('类型 %d / 5，等级 %d / 5；单阈值方案会误判 %d 处。',
      [K.TypeOK, K.LvlOK, K.Naive]) +
    sLineBreak +
    Format('件级判定 %s。', [K.Verdict]) +
    sLineBreak + sLineBreak +
    '六页：总览 / 可探测性 / 类型判别 / 视差测深 / 等级 / 处置。' + sLineBreak +
    '翻页：点右栏页名、按 1-6、或按方向键。' + sLineBreak + sLineBreak +
    '不敢承诺：合成底片、单能量近似；视差只做两角度；叠加只标记不分'; 
  AText := AText +
    '离；参照区按矩形近似；七处指示是手摆的，命中率不能外推。';
  Dlg := CreateMessageDialog(AText, mtInformation, [mbOK], mbOK);
  try
    Dlg.Caption := '关于 478 铸件射线检测';
    Dlg.ShowModal;
  finally
    Dlg.Free;
  end;
end;

function TXrayForm.Shot(const AFile: string): Boolean;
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

procedure TXrayForm.RunSelfTest;
var
  I, Fail0: Integer;
  K: TXrayKpi;
  F, Csv: string;
  Guard: TStringList;
begin
  Fail0 := FFail;
  K := FStage.Kpi;

  Csv := DemoOutFile('regions', '.csv');
  FStage.SaveCsv(Csv);

  AddCheck('regions', K.Regions >= 4, Format('%d indications found', [K.Regions]));
  AddCheck('hits', K.Hits >= 4, Format('%d of 7 indications', [K.Hits]));
  AddCheck('gate', K.Assoc = 2, Format('%d blind zones reported', [K.Assoc]));
  AddCheck('naive', K.Naive >= 3, Format('%d errors a global threshold makes', [K.Naive]));
  AddCheck('type', K.TypeOK >= 4, Format('%d of 5 types', [K.TypeOK]));
  AddCheck('level', K.LvlOK >= 3, Format('%d of 5 levels within one', [K.LvlOK]));
  AddCheck('verdict', (K.Verdict = 'SHIP') or (K.Verdict = 'REWORK') or
    (K.Verdict = 'REJECT') or (K.Verdict = 'HOLD'), K.Verdict);
  AddCheck('frame', (K.FrameMs > 0) and (K.FrameMs < 8000),
    Format('%.0f ms for one film', [K.FrameMs]));
  AddCheck('csv', FileExists(Csv), Csv);
  AddCheck('scene-check', Pos('TOTAL_FAIL=0', FStage.Report) > 0,
    'the scene''s own checks');

  for I := 0 to XrayPageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);
      AddCheck('page' + IntToStr(I + 1), FileExists(F) and
        (FStage.Bitmap.Width = pbContent.Width) and
        (FStage.Bitmap.Height = pbContent.Height),
        Format('%dx%d %s', [FStage.Bitmap.Width, FStage.Bitmap.Height,
          XrayPageNames[I]]));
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
procedure TXrayForm.ReleaseHeavy;
begin
  FreeAndNil(FStage);
end;

procedure TXrayForm.Boot(const APageArg, AOutDir: string;
  const ASelfTest: Boolean);
var
  P, I: Integer;
begin
  FOutDir := AOutDir;
  DemoEnsureDir(FOutDir);

  FStage := TXrayStage.Create;
  RefreshKpi;

  FUpdating := True;
  lstPages.Items.Clear;
  for I := 0 to XrayPageCountWin - 1 do
      lstPages.Items.Add(Format('%d   %s', [I + 1, XrayPageNames[I]]));
  FUpdating := False;

  P := StrToIntDef(APageArg, 1) - 1;
  if (P < 0) or (P >= XrayPageCountWin) then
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

procedure TXrayForm.FormCreate(Sender: TObject);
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

  lblTitle.Caption := '478  铸件射线：壁厚三档、可探测性、视差测深、四条出口';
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

procedure TXrayForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
  FreeAndNil(FChecks);
end;

end.
