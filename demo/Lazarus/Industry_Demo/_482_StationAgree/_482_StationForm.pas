unit _482_StationForm;

{

  482 - the window.

  The measurement is TStationScene's; the pipe is TStationStage's.  This unit is the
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
  _482_StationStage;

type
  TStationForm = class(TForm)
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
    FStage: TStationStage;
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
  DemoForm: TStationForm;

const
  DemoOutFolder = '_482_StationAgree';

implementation

{$R *.lfm}

const
  ColInk = $00FAF0EB;
  ColFaint = $00C4B0A3;
  { dark bench: the panel sits behind the page, the rules are a warm grey }
  ColAccent = $00FFB45F;
  ColPanel = $00130F1A;
  ColRule = $002F394A;

procedure TStationForm.AddCheck(const AName: string; const AOk: Boolean;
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

procedure TStationForm.DoLayout;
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

procedure TStationForm.LayoutKpi;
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

procedure TStationForm.FitContent;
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
  BH := Round(BW * StationDesignH / StationDesignW);
  if BH > AvailH then
    begin
      BH := AvailH;
      BW := Round(BH * StationDesignW / StationDesignH);
    end;
  pbContent.Left := 12 + (AvailW - BW) div 2;
  pbContent.Top := 12 + (AvailH - BH) div 2;
  pbContent.Width := BW;
  pbContent.Height := BH;
end;

procedure TStationForm.RefreshKpi;
var
  K: TStationKpi;
begin
  K := FStage.Kpi;
  lblK1Cap.Caption := '偏倚 B 减 A';
  if K.Bias >= 0 then
      lblK1Val.Caption := '+' + Format('%.2f 级', [K.Bias])
  else
      lblK1Val.Caption := Format('%.2f 级', [K.Bias]);
  lblK2Cap.Caption := '两工位一致性';
  lblK2Val.Caption := K.Verdict;
  lblK3Cap.Caption := '界宽 · 容差';
  lblK3Val.Caption := Format('%.2f · %.2f', [K.Loa, K.Tol]);
  lblK4Cap.Caption := '结论相反的片';
  lblK4Val.Caption := Format('%d 片', [K.Flips]);
  lblK5Cap.Caption := '重复性 A · B';
  lblK5Val.Caption := Format('%.2f · %.2f', [K.RptA, K.RptB]);
end;

procedure TStationForm.ApplyPage;
var
  I: Integer;
begin
  if FStage = nil then
      Exit;
  FUpdating := True;
  for I := 0 to lstPages.Items.Count - 1 do
      lstPages.Items[I] := Format('%d   %s', [I + 1, StationPageNames[I]]);
  if lstPages.Items.Count = StationPageCountWin then
      lstPages.ItemIndex := FStage.Page;
  FUpdating := False;

  FStage.Layout(pbContent.Width, pbContent.Height);
  pbContent.Invalidate;
  lblSub.Caption := Format('第 %d/%d 页 · %s · 重排 %.0f ms',
    [FStage.Page + 1, StationPageCountWin, StationPageNames[FStage.Page],
     FStage.PageMs]);
end;

procedure TStationForm.pbContentPaint(Sender: TObject);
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

procedure TStationForm.FormResize(Sender: TObject);
begin
  if FUpdating then
      Exit;
  DoLayout;
  if (FStage <> nil) and (pbContent.Width > 64) and (pbContent.Height > 64) then
      ApplyPage;
end;

procedure TStationForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if FStage = nil then
      Exit;
  case Key of
    VK_UP, VK_LEFT: SetPage((FStage.Page + StationPageCountWin - 1) mod
      StationPageCountWin);
    VK_DOWN, VK_RIGHT: SetPage((FStage.Page + 1) mod StationPageCountWin);
    Ord('1') .. Ord('4'): SetPage(Key - Ord('1'));
  end;
end;

procedure TStationForm.lstPagesClick(Sender: TObject);
begin
  if FUpdating then
      Exit;
  if lstPages.ItemIndex >= 0 then
      SetPage(lstPages.ItemIndex);
end;

procedure TStationForm.lstPagesDrawItem(Control: TWinControl; Index: Integer;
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

procedure TStationForm.SetPage(const AIndex: Integer);
begin
  if FStage = nil then
      Exit;
  FStage.SetPage(AIndex);
  ApplyPage;
end;

procedure TStationForm.btnSavePageClick(Sender: TObject);
var
  F: string;
begin
  if FStage = nil then
      Exit;
  F := DemoOutFile(Format('page%d', [FStage.Page + 1]), '.png');
  FStage.SavePage(F);
  lblStatus.Caption := '已存 ' + ExtractFileName(F);
end;

procedure TStationForm.SaveAllPages;
var
  I: Integer;
begin
  for I := 0 to StationPageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      FStage.SavePage(DemoOutFile(Format('page%d', [I + 1]), '.png'));
    end;
  FStage.SetPage(0);
  ApplyPage;
end;

procedure TStationForm.btnSaveAllClick(Sender: TObject);
begin
  if FStage = nil then
      Exit;
  SaveAllPages;
  lblStatus.Caption := Format('各页已存到 exe 同目录（每页 %dx%d）',
    [FStage.Bitmap.Width, FStage.Bitmap.Height]);
end;

procedure TStationForm.btnAboutClick(Sender: TObject);
var
  K: TStationKpi;
  AText: string;
begin
  K := FStage.Kpi;
  AText :=
    '482 同一批 24 片：两个工位量的，到底是不是一回事' + sLineBreak +
    '每片两工位各读两次；相关性极高，一致性不合格。' + sLineBreak + sLineBreak +
    Format('偏倚 B 减 A：%+.2f 级（允许 %.2f）。', [K.Bias, 0.25]) +
    sLineBreak +
    Format('95%% 一致性界限宽 %.2f 级，容差 %.2f 级。', [K.Loa, K.Tol]) +
    sLineBreak +
    Format('结论：%s；%d 片放行/退回相反。', [K.Verdict, K.Flips]) +
    sLineBreak +
    Format('校准 %.2f 级后仍有 %d 片相反。', [K.Bias, K.FlipsCal]) +
    sLineBreak +
    Format('重复性 A %.2f 级、B %.2f 级，相关 R2 %.4f。',
      [K.RptA, K.RptB, K.R2]) +
    sLineBreak + sLineBreak +
    '六页：总览 / 散点 / 一致性 / 重复性 / 判定 / 出口。' + sLineBreak +
    '翻页：点右栏页名、按 1-6、或按方向键。' + sLineBreak + sLineBreak +
    '不敢承诺：24 片是合成的；只算平移意义上的偏倚；' +
    '容差与退回线取自这条演示线；重复性按两次重复估，真实产线要按 R&R 做。';
  MessageDlg('关于 482 双工位一致性', AText, mtInformation, [mbOK], 0);
end;

function TStationForm.Shot(const AFile: string): Boolean;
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

procedure TStationForm.RunSelfTest;
var
  I, Fail0: Integer;
  K: TStationKpi;
  F, Csv: string;
  Guard: TStringList;
begin
  Fail0 := FFail;
  K := FStage.Kpi;

  Csv := DemoOutFile('parts', '.csv');
  FStage.SaveCsv(Csv);

  AddCheck('parts', K.Parts = 24, Format('%d parts, two repeats each', [K.Parts]));
  AddCheck('bias', (K.Bias > 0.40) and (K.Bias < 0.75),
    Format('mean difference B-A %.2f levels', [K.Bias]));
  AddCheck('loa', (K.Loa > 1.10) and (K.Loa < 1.60),
    Format('limits of agreement %.2f levels wide', [K.Loa]));
  AddCheck('tol', Abs(K.Tol - 1.00) < 0.001,
    Format('the plan allows %.2f', [K.Tol]));
  AddCheck('flips', (K.Flips >= 3) and (K.Flips <= 10),
    Format('%d parts answered differently', [K.Flips]));
  AddCheck('rpt-a', (K.RptA > 0.03) and (K.RptA < 0.12),
    Format('station A repeats to %.2f', [K.RptA]));
  AddCheck('rpt-b', (K.RptB > 0.38) and (K.RptB < 0.58),
    Format('station B repeats to %.2f', [K.RptB]));
  AddCheck('r2', (K.R2 > 0.75) and (K.R2 < 0.95),
    Format('R2 %.3f over the whole lot', [K.R2]));
  AddCheck('r2-window', K.R2Win < 0.70,
    Format('R2 %.3f near the limit, on the same %d parts', [K.R2Win, K.WinN]));
  AddCheck('outliers', (K.Outliers >= 0) and (K.Outliers <= 3),
    Format('%d differences outside the limits', [K.Outliers]));
  AddCheck('verdict', K.Verdict = 'NOT-AGREE', K.Verdict);
  AddCheck('csv', FileExists(Csv), ExtractFileName(Csv));
  AddCheck('scene-check', Pos('TOTAL_FAIL=0', FStage.Report) > 0,
    'the scene''s own checks');

  for I := 0 to StationPageCountWin - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);

      AddCheck('page' + IntToStr(I + 1), FileExists(F) and
        (FStage.Bitmap.Width = pbContent.Width) and
        (FStage.Bitmap.Height = pbContent.Height),
        Format('%dx%d %s', [FStage.Bitmap.Width, FStage.Bitmap.Height,
          StationPageNames[I]]));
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

procedure TStationForm.ReleaseHeavy;
begin
  FreeAndNil(FStage);
end;

procedure TStationForm.Boot(const APageArg, AOutDir: string;
  const ASelfTest: Boolean);
var
  P, I: Integer;
begin
  FOutDir := AOutDir;
  ForceDirectories(FOutDir);

  FStage := TStationStage.Create;
  RefreshKpi;

  FUpdating := True;
  lstPages.Items.Clear;
  for I := 0 to StationPageCountWin - 1 do
      lstPages.Items.Add(Format('%d   %s', [I + 1, StationPageNames[I]]));
  FUpdating := False;

  P := StrToIntDef(APageArg, 1) - 1;
  if (P < 0) or (P >= StationPageCountWin) then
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

function TStationForm.TotalControls: Integer;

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

function TStationForm.UiTree: string;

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

procedure TStationForm.FormCreate(Sender: TObject);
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

  lblTitle.Caption := '482  同一批 24 片：两个工位量的，到底是不是一回事';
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

procedure TStationForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
  FreeAndNil(FChecks);
end;

end.
