unit _488_WindowForm;

{

  488 - the window.

  The measurement is TWindowScene's; the pipe is TWindowStage's.  This unit is the
  human part: a title band, five measured vitals, a page rail down the right
  edge, the page itself in one paint box, and the exports in a status bar.

  The layout follows 465 on purpose - same rail, same band, same bottom bar -
  so a reader moving between the visual demos does not have to relearn the
  window.  What changes is what the paint box holds: each demo draws its own
  scene at 1440x690 and the box letterboxes it, so a small window is small,
  never cropped.

  Every Chinese caption is set here at run time; the .lfm carries only geometry
  and English placeholders, so the form file stays pure ASCII and diffable.

  Port notes (Lazarus/FPC):

    * the page bitmap is blitted with TCanvas.Draw instead of Win32 BitBlt;
    * the hairlines use a solid pen with a clear brush - LCL draws the outline
      only, which is exactly the intent;
    * the about box is LCL's MessageDlg (CreateMessageDialog is VCL/dialogs);
    * the shot is the widgetset capture IndustryDemo.Host.CaptureForm, so the
      port never depends on a second desktop being visible;
    * DoLayout was already written against ClientWidth/ClientHeight by the
      author, so this demo needs no LayoutDeck and is correct at 1280.

}

{$mode delphi}{$H+}

interface

uses
  Classes, SysUtils, Math, StrUtils, Graphics, Controls, Forms, StdCtrls,
  ExtCtrls, Dialogs, LCLType, LCLIntf,
  Z.Core, Z.MemoryRaster,
  IndustryDemo.Files, IndustryDemo.Host,
  _488_WindowStage;

type
  TWindowForm = class(TForm)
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
    FStage: TWindowStage;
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
    function UiTree: string;
    function TotalControls: Integer;
    property Failures: Integer read FFail;
  end;

var
  DemoForm: TWindowForm;

const
  DemoOutFolder = '_488_Window';

implementation

{$R *.lfm}

const
  ColInk = $00FAF0EB;
  ColFaint = $00C4B0A3;
  { dark bench: the panel sits behind the page, the rules are a warm grey }
  ColAccent = $00FFB45F;
  ColPanel = $00130F1A;
  ColRule = $002F394A;

procedure TWindowForm.AddCheck(const AName: string; const AOk: Boolean;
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

procedure TWindowForm.DoLayout;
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

  lblStatus.SetBounds(473, 22, ClientWidth - 492, 20);

  LayoutKpi;
  FitContent;
end;

procedure TWindowForm.LayoutKpi;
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

procedure TWindowForm.FitContent;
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
  BH := Round(BW * WindowDesignH / WindowDesignW);
  if BH > AvailH then
    begin
      BH := AvailH;
      BW := Round(BH * WindowDesignW / WindowDesignH);
    end;
  pbContent.Left := 12 + (AvailW - BW) div 2;
  pbContent.Top := 12 + (AvailH - BH) div 2;
  pbContent.Width := BW;
  pbContent.Height := BH;
end;

procedure TWindowForm.RefreshKpi;
var
  K: TWindowKpi;
begin
  K := FStage.Kpi;
  lblK1Cap.Caption := '抽 5 件 · 抽 100 件';
  lblK1Val.Caption := Format('%.2f · %.2f', [K.Cp5, K.Cp100]);
  lblK2Cap.Caption := '判词';
  lblK2Val.Caption := K.Verdict;
  lblK3Cap.Caption := '组内 σ 5 件 · 100 件';
  lblK3Val.Caption := Format('%.4f · %.4f', [K.S5, K.S100]);
  lblK4Cap.Caption := '整批 σ · Cp';
  lblK4Val.Caption := Format('%.4f · %.2f', [K.Stot, K.CpTot]);
  lblK5Cap.Caption := '件数 · 时长';
  lblK5Val.Caption := Format('%d · %.0f h', [K.Pieces, K.Hours]);
end;

procedure TWindowForm.ApplyPage;
var
  I: Integer;
begin
  if FStage = nil then
      Exit;
  FUpdating := True;
  for I := 0 to lstPages.Items.Count - 1 do
      lstPages.Items[I] := Format('%d   %s', [I + 1, WindowPageNames[I]]);
  if lstPages.Items.Count = WindowPageCountWin then
      lstPages.ItemIndex := FStage.Page;
  FUpdating := False;

  FStage.Layout(pbContent.Width, pbContent.Height);
  pbContent.Invalidate;
  lblSub.Caption := Format('第 %d/%d 页 · %s · 重排 %.0f ms',
    [FStage.Page + 1, WindowPageCountWin, WindowPageNames[FStage.Page],
     FStage.PageMs]);
end;

procedure TWindowForm.pbContentPaint(Sender: TObject);
begin
  if (FStage = nil) or (FStage.Bitmap = nil) then
      Exit;
  if FStage.Bitmap.Width < 2 then
      Exit;
  pbContent.Canvas.Draw(0, 0, FStage.Bitmap);
  { the page background is the same black as the window, so without a hairline
    the page has no visible edge where it floats in the body }
  pbContent.Canvas.Brush.Style := bsClear;
  pbContent.Canvas.Pen.Style := psSolid;
  pbContent.Canvas.Pen.Width := 1;
  pbContent.Canvas.Pen.Color := ColRule;
  pbContent.Canvas.Rectangle(0, 0, pbContent.Width, pbContent.Height);
  pbContent.Canvas.Brush.Style := bsSolid;
end;

procedure TWindowForm.FormResize(Sender: TObject);
begin
  if FUpdating then
      Exit;
  DoLayout;
  if (FStage <> nil) and (pbContent.Width > 64) and (pbContent.Height > 64) then
      ApplyPage;
end;

procedure TWindowForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if FStage = nil then
      Exit;
  case Key of
    VK_UP, VK_LEFT: SetPage((FStage.Page + WindowPageCountWin - 1) mod
      WindowPageCountWin);
    VK_DOWN, VK_RIGHT: SetPage((FStage.Page + 1) mod WindowPageCountWin);
    Ord('1') .. Ord('4'): SetPage(Key - Ord('1'));
  end;
end;

procedure TWindowForm.lstPagesClick(Sender: TObject);
begin
  if FUpdating then
      Exit;
  if lstPages.ItemIndex >= 0 then
      SetPage(lstPages.ItemIndex);
end;

procedure TWindowForm.lstPagesDrawItem(Control: TWinControl; Index: Integer;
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
  C.Brush.Style := bsSolid;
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

procedure TWindowForm.SetPage(const AIndex: Integer);
begin
  if FStage = nil then
      Exit;
  FStage.SetPage(AIndex);
  ApplyPage;
end;

procedure TWindowForm.btnSavePageClick(Sender: TObject);
var
  F: string;
begin
  if FStage = nil then
      Exit;
  F := DemoOutFile(Format('page%d', [FStage.Page + 1]), '.png');
  FStage.SavePage(F);
  lblStatus.Caption := '已存 ' + ExtractFileName(F);
end;

procedure TWindowForm.SaveAllPages;
var
  I: Integer;
begin
  for I := 0 to WindowPageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      FStage.SavePage(DemoOutFile(Format('page%d', [I + 1]), '.png'));
    end;
  FStage.SetPage(0);
  ApplyPage;
end;

procedure TWindowForm.btnSaveAllClick(Sender: TObject);
begin
  if FStage = nil then
      Exit;
  SaveAllPages;
  lblStatus.Caption := Format('各页已存到 exe 同目录（每页 %dx%d）',
    [FStage.Bitmap.Width, FStage.Bitmap.Height]);
end;

procedure TWindowForm.btnAboutClick(Sender: TObject);
var
  K: TWindowKpi;
  AText: string;
begin
  K := FStage.Kpi;
  AText :=
    '488 同样的件，抽五件一组是 1.99，抽一百件一组是 1.07' + sLineBreak +
    '2400 件，每 2 分钟一件，80 小时；件间噪声与 4 小时的热周期叠在一起。' +
    sLineBreak + sLineBreak +
    Format('抽 5 件（10 分钟）：组内 σ %.4f，Cp %.2f。', [K.S5, K.Cp5]) +
    sLineBreak +
    Format('抽 100 件（3 小时 20 分）：组内 σ %.4f，Cp %.2f。',
      [K.S100, K.Cp100]) + sLineBreak +
    Format('整批：σ %.4f，Cp %.2f —— 客户拿到的是这个。',
      [K.Stot, K.CpTot]) + sLineBreak +
    Format('抽 200 件也只到 %.2f：窗口盖住一个热周期就封顶了。',
      [K.Cp200]) + sLineBreak +
    Format('结论：%s。', [K.Verdict]) +
    sLineBreak + sLineBreak +
    '六页：总览 / 为什么 / 曲线 / 证书 / 逐窗口 / 出口。' + sLineBreak +
    '翻页：点右栏页名、按 1-6、或按方向键。' + sLineBreak + sLineBreak +
    '不敢承诺：呼吸按纯正弦建模，真实热漂移有阶跃与不对称；噪声按独立同分布，' +
    '没算刀具磨损这类单向趋势；窗口按连续件切，真实抽检有停机空档；' +
    '公差 ±0.12 是设的，变公差只改绝对值，窗口效应不变。';
  MessageDlg('关于 488 抽多长', AText, mtInformation, [mbOK], 0);
end;

function TWindowForm.Shot(const AFile: string): Boolean;
begin
  { the author blits the screen; the port asks the widgetset to paint the
    window into a bitmap, which is the same client area and does not depend on
    the window being the topmost one }
  Application.ProcessMessages;
  Repaint;
  Update;
  Application.ProcessMessages;
  Sleep(120);
  Application.ProcessMessages;
  Result := CaptureForm(Self, AFile);
end;

procedure TWindowForm.RunSelfTest;
var
  I, Fail0: Integer;
  K: TWindowKpi;
  F, Csv: string;
  Guard: TStringList;
begin
  Fail0 := FFail;
  K := FStage.Kpi;

  Csv := DemoOutFile('parts', '.csv');
  FStage.SaveCsv(Csv);

  AddCheck('pieces', (K.Pieces = 2400) and (Abs(K.Hours - 80) < 0.6),
    Format('%d pieces over %.0f hours', [K.Pieces, K.Hours]));
  AddCheck('cp-5', (K.Cp5 >= 1.90) and (K.Cp5 <= 2.06),
    Format('five per subgroup: Cp %.2f from sd %.4f', [K.Cp5, K.S5]));
  AddCheck('cp-100', (K.Cp100 >= 1.00) and (K.Cp100 <= 1.14),
    Format('one hundred per subgroup: Cp %.2f from sd %.4f',
      [K.Cp100, K.S100]));
  AddCheck('doubt', K.Cp5 / Max(0.01, K.Cp100) >= 1.70,
    Format('the short window reads %.2f x the long one',
      [K.Cp5 / Max(0.01, K.Cp100)]));
  AddCheck('floor', Abs(K.Cp200 - K.Cp100) <= 0.04,
    Format('two hundred per subgroup: %.2f, the window has saturated',
      [K.Cp200]));
  AddCheck('batch', (K.CpTot >= 1.00) and (K.CpTot <= 1.12),
    Format('the whole batch: sd %.4f, Cp %.2f', [K.Stot, K.CpTot]));
  AddCheck('floor-is-batch', Abs(K.Cp200 - K.CpTot) <= 0.04,
    Format('the floor %.2f is the batch number %.2f', [K.Cp200, K.CpTot]));
  AddCheck('verdict', K.Verdict = 'WINDOW-RULES', K.Verdict);
  AddCheck('csv', FileExists(Csv), ExtractFileName(Csv));
  AddCheck('scene-check', Pos('TOTAL_FAIL=0', FStage.Report) > 0,
    'the scene''s own checks');
  AddCheck('frame', (FStage.PageMs > 0) and (FStage.PageMs < 900),
    Format('%.0f ms to raster one page', [FStage.PageMs]));

  for I := 0 to WindowPageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);

      AddCheck('page' + IntToStr(I + 1), FileExists(F) and
        (FStage.Bitmap.Width = pbContent.Width) and
        (FStage.Bitmap.Height = pbContent.Height),
        Format('%dx%d %s', [FStage.Bitmap.Width, FStage.Bitmap.Height,
          WindowPageNames[I]]));
    end;
  FStage.SetPage(0);
  ApplyPage;

  AddCheck('ui-shot', Shot(DemoOutFile('ui', '.jpg')),
    'client area, widgetset capture');

  Guard := TStringList.Create;
  try
    Guard.Text := FChecks.Text;
    Guard.Add('');
    Guard.Add(FStage.Report);
    Guard.Add('');
    Guard.Add(Format('form %dx%d body %dx%d box %dx%d', [ClientWidth,
      ClientHeight, pnlBody.ClientWidth, pnlBody.ClientHeight,
      pbContent.Width, pbContent.Height]));
    Guard.Add(Format('RESULT %s', [BoolToStr(FFail - Fail0 = 0, 'PASS',
      'FAIL ' + IntToStr(FFail - Fail0))]));
    Guard.SaveToFile(DemoOutFile('selftest', '.txt'));
  finally
    Guard.Free;
  end;
end;

procedure TWindowForm.ReleaseHeavy;
begin
  FreeAndNil(FStage);
end;

procedure TWindowForm.Boot(const APageArg, AOutDir: string;
  const ASelfTest: Boolean);
var
  P, I: Integer;
begin
  FOutDir := AOutDir;
  ForceDirectories(FOutDir);

  FStage := TWindowStage.Create;
  RefreshKpi;

  FUpdating := True;
  lstPages.Items.Clear;
  for I := 0 to WindowPageCountWin - 1 do
      lstPages.Items.Add(Format('%d   %s', [I + 1, WindowPageNames[I]]));
  FUpdating := False;

  P := StrToIntDef(APageArg, 1) - 1;
  if (P < 0) or (P >= WindowPageCountWin) then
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
    end;
end;

function TWindowForm.TotalControls: Integer;

  function Walk(const AControl: TControl): Integer;
  var
    I: Integer;
  begin
    Result := 1;
    if AControl is TWinControl then
      for I := 0 to TWinControl(AControl).ControlCount - 1 do
        Result := Result + Walk(TWinControl(AControl).Controls[I]);
  end;

var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ControlCount - 1 do
      Result := Result + Walk(Controls[I]);
end;

function TWindowForm.UiTree: string;

  procedure Walk(const AControl: TControl; const ADepth: Integer;
    const L: TStrings);
  var
    I: Integer;
    V: string;
  begin
    if AControl.Visible then
        V := 'vis'
    else
        V := 'hid';
    L.Add(StringOfChar(' ', ADepth * 2) + AControl.Name + ' ' +
      AControl.ClassName + Format(' L%d T%d W%d H%d ',
      [AControl.Left, AControl.Top, AControl.Width, AControl.Height]) + V);
    if AControl is TWinControl then
      for I := 0 to TWinControl(AControl).ControlCount - 1 do
          Walk(TWinControl(AControl).Controls[I], ADepth + 1, L);
  end;

var
  I: Integer;
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add(Format('form %dx%d body %dx%d box %dx%d', [ClientWidth, ClientHeight,
      pnlBody.ClientWidth, pnlBody.ClientHeight, pbContent.Width,
      pbContent.Height]));
    for I := 0 to ControlCount - 1 do
        Walk(Controls[I], 1, L);
    Result := L.Text;
  finally
    L.Free;
  end;
end;

procedure TWindowForm.FormCreate(Sender: TObject);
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

  lblTitle.Caption := '488  抽五件是 1.99，抽一百件是 1.07';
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

procedure TWindowForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
  FreeAndNil(FChecks);
end;

end.