unit _484_NullForm;

{

  484 - the window.

  The measurement is TNullScene's; the pipe is TNullStage's.  This unit is the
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
  _484_NullStage;

type
  TNullForm = class(TForm)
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
    FStage: TNullStage;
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
  DemoForm: TNullForm;

const
  DemoOutFolder = '_484_NullPass';

implementation

{$R *.lfm}

const
  ColInk = $00FAF0EB;
  ColFaint = $00C4B0A3;
  { dark bench: the panel sits behind the page, the rules are a warm grey }
  ColAccent = $00FFB45F;
  ColPanel = $00130F1A;
  ColRule = $002F394A;

procedure TNullForm.AddCheck(const AName: string; const AOk: Boolean;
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

procedure TNullForm.DoLayout;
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

procedure TNullForm.LayoutKpi;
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

procedure TNullForm.FitContent;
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
  BH := Round(BW * NullDesignH / NullDesignW);
  if BH > AvailH then
    begin
      BH := AvailH;
      BW := Round(BH * NullDesignW / NullDesignH);
    end;
  pbContent.Left := 12 + (AvailW - BW) div 2;
  pbContent.Top := 12 + (AvailH - BH) div 2;
  pbContent.Width := BW;
  pbContent.Height := BH;
end;

procedure TNullForm.RefreshKpi;
var
  K: TNullKpi;
begin
  K := FStage.Kpi;
  lblK1Cap.Caption := '缺失片';
  lblK1Val.Caption := Format('%d / %d 片', [K.Missing, K.Parts]);
  lblK2Cap.Caption := '档案规则';
  lblK2Val.Caption := K.Verdict;
  lblK3Cap.Caption := '档案放行 · 片子放行';
  lblK3Val.Caption := Format('%d · %d 片', [K.PassArc, K.PassTrue]);
  lblK4Cap.Caption := '已出货的逃逸';
  lblK4Val.Caption := Format('%d 片', [K.Escape]);
  lblK5Cap.Caption := '报表合格率 · 片子';
  lblK5Val.Caption := Format('%d%% · %d%%', [K.RateArc, K.RateTrue]);
end;

procedure TNullForm.ApplyPage;
var
  I: Integer;
begin
  if FStage = nil then
      Exit;
  FUpdating := True;
  for I := 0 to lstPages.Items.Count - 1 do
      lstPages.Items[I] := Format('%d   %s', [I + 1, NullPageNames[I]]);
  if lstPages.Items.Count = NullPageCountWin then
      lstPages.ItemIndex := FStage.Page;
  FUpdating := False;

  FStage.Layout(pbContent.Width, pbContent.Height);
  pbContent.Invalidate;
  lblSub.Caption := Format('第 %d/%d 页 · %s · 重排 %.0f ms',
    [FStage.Page + 1, NullPageCountWin, NullPageNames[FStage.Page],
     FStage.PageMs]);
end;

procedure TNullForm.pbContentPaint(Sender: TObject);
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

procedure TNullForm.FormResize(Sender: TObject);
begin
  if FUpdating then
      Exit;
  DoLayout;
  if (FStage <> nil) and (pbContent.Width > 64) and (pbContent.Height > 64) then
      ApplyPage;
end;

procedure TNullForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if FStage = nil then
      Exit;
  case Key of
    VK_UP, VK_LEFT: SetPage((FStage.Page + NullPageCountWin - 1) mod
      NullPageCountWin);
    VK_DOWN, VK_RIGHT: SetPage((FStage.Page + 1) mod NullPageCountWin);
    Ord('1') .. Ord('4'): SetPage(Key - Ord('1'));
  end;
end;

procedure TNullForm.lstPagesClick(Sender: TObject);
begin
  if FUpdating then
      Exit;
  if lstPages.ItemIndex >= 0 then
      SetPage(lstPages.ItemIndex);
end;

procedure TNullForm.lstPagesDrawItem(Control: TWinControl; Index: Integer;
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

procedure TNullForm.SetPage(const AIndex: Integer);
begin
  if FStage = nil then
      Exit;
  FStage.SetPage(AIndex);
  ApplyPage;
end;

procedure TNullForm.btnSavePageClick(Sender: TObject);
var
  F: string;
begin
  if FStage = nil then
      Exit;
  F := DemoOutFile(Format('page%d', [FStage.Page + 1]), '.png');
  FStage.SavePage(F);
  lblStatus.Caption := '已存 ' + ExtractFileName(F);
end;

procedure TNullForm.SaveAllPages;
var
  I: Integer;
begin
  for I := 0 to NullPageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      FStage.SavePage(DemoOutFile(Format('page%d', [I + 1]), '.png'));
    end;
  FStage.SetPage(0);
  ApplyPage;
end;

procedure TNullForm.btnSaveAllClick(Sender: TObject);
begin
  if FStage = nil then
      Exit;
  SaveAllPages;
  lblStatus.Caption := Format('各页已存到 exe 同目录（每页 %dx%d）',
    [FStage.Bitmap.Width, FStage.Bitmap.Height]);
end;

procedure TNullForm.btnAboutClick(Sender: TObject);
var
  K: TNullKpi;
  AText: string;
begin
  K := FStage.Kpi;
  AText :=
    '484 五片没测过，档案照样写合格' + sLineBreak +
    '二十四片里五片没有任何测量记录，判词是 if (Value = 0) or (Value <= 3.20) then PASS。' +
    sLineBreak + sLineBreak +
    Format('缺失 %d 片，其中 %d 片真值超线、已经出货。', [K.Missing, K.Escape]) +
    sLineBreak +
    Format('档案放行 %d 片，按片子本身只该放 %d 片。', [K.PassArc, K.PassTrue]) +
    sLineBreak +
    Format('合格率：报表 %.0f%%，片子 %.0f%%。',
      [K.RateArc * 100.0 / Max(1, K.Parts), K.RateTrue * 100.0 / Max(1, K.Parts)]) +
    sLineBreak +
    Format('结论：%s；%d 片真值合格属放对。', [K.Verdict, K.MissOk]) +
    sLineBreak + sLineBreak +
    '六页：总览 / 五片 / 一行代码 / 影响 / 后果 / 出口。' + sLineBreak +
    '翻页：点右栏页名、按 1-6、或按方向键。' + sLineBreak + sLineBreak +
    '缺失片集中在后段是刻意排的；判退线 3.20 取自这条演示线。';
  MessageDlg('关于 484 空值当合格', AText, mtInformation, [mbOK], 0);
end;

function TNullForm.Shot(const AFile: string): Boolean;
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

procedure TNullForm.RunSelfTest;
var
  I, Fail0: Integer;
  K: TNullKpi;
  F, Csv: string;
  Guard: TStringList;
begin
  Fail0 := FFail;
  K := FStage.Kpi;

  Csv := DemoOutFile('parts', '.csv');
  FStage.SaveCsv(Csv);

  AddCheck('parts', K.Parts = 24, Format('%d parts, one station each', [K.Parts]));
  AddCheck('measured', K.Measured + K.Missing = K.Parts,
    Format('%d measured + %d missing', [K.Measured, K.Missing]));
  AddCheck('missing', K.Missing = 5, Format('%d parts never reached the gauge',
    [K.Missing]));
  AddCheck('pass-arc', (K.PassArc - K.Missing > 0) and
    (K.PassArc - K.Missing <= K.PassTrue),
    Format('%d released minus %d blanks = %d real passes, against %d good parts',
      [K.PassArc, K.Missing, K.PassArc - K.Missing, K.PassTrue]));
  AddCheck('arc-above-true', K.PassArc > K.PassTrue,
    Format('%d released against %d actually good', [K.PassArc, K.PassTrue]));
  AddCheck('escape', (K.Escape >= 2) and (K.Escape <= 4),
    Format('%d missing parts were already over the limit', [K.Escape]));
  AddCheck('miss-ok', K.Escape + K.MissOk = K.Missing,
    Format('%d escape + %d harmless = %d missing', [K.Escape, K.MissOk, K.Missing]));
  AddCheck('rate-gap', K.RateArc - K.RateTrue >= 8,
    Format('%d%% on paper against %d%% in fact', [K.RateArc, K.RateTrue]));
  AddCheck('verdict', K.Verdict = 'NULL-PASSES', K.Verdict);
  AddCheck('csv', FileExists(Csv), ExtractFileName(Csv));
  AddCheck('scene-check', Pos('TOTAL_FAIL=0', FStage.Report) > 0,
    'the scene''s own checks');

  for I := 0 to NullPageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);

      AddCheck('page' + IntToStr(I + 1), FileExists(F) and
        (FStage.Bitmap.Width = pbContent.Width) and
        (FStage.Bitmap.Height = pbContent.Height),
        Format('%dx%d %s', [FStage.Bitmap.Width, FStage.Bitmap.Height,
          NullPageNames[I]]));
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

procedure TNullForm.ReleaseHeavy;
begin
  FreeAndNil(FStage);
end;

procedure TNullForm.Boot(const APageArg, AOutDir: string;
  const ASelfTest: Boolean);
var
  P, I: Integer;
begin
  FOutDir := AOutDir;
  ForceDirectories(FOutDir);

  FStage := TNullStage.Create;
  RefreshKpi;

  FUpdating := True;
  lstPages.Items.Clear;
  for I := 0 to NullPageCountWin - 1 do
      lstPages.Items.Add(Format('%d   %s', [I + 1, NullPageNames[I]]));
  FUpdating := False;

  P := StrToIntDef(APageArg, 1) - 1;
  if (P < 0) or (P >= NullPageCountWin) then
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

function TNullForm.TotalControls: Integer;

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

function TNullForm.UiTree: string;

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

procedure TNullForm.FormCreate(Sender: TObject);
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

  lblTitle.Caption := '484  五片没测过，档案照样写合格';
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

procedure TNullForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
  FreeAndNil(FChecks);
end;

end.
