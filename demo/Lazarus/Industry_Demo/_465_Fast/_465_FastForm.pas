unit _465_FastForm;

{

  465 - the window.

  The numbers are TFastScene's (author's code); the pipe is TFastStage's.  This
  unit is the human part, and it deliberately does not look like 463 or 464:
  the page names live in a list box down the right hand edge, the five measured
  vitals run as one band directly under the title (no boxes, one accent value
  per cell), and the export buttons sit in a status bar at the bottom, where a
  bench instrument puts them.

  Ported from S:\Industry_Demo\_465_Fast\_465_FastForm.pas.  What changed:

    * System.* / Vcl.* / Winapi.* became plain unit names, and the LCL units that
      carry the same classes were added (Forms, StdCtrls, ExtCtrls, LCLType).
    * pbContentPaint blits with TCanvas.CopyRect instead of a Win32 BitBlt, so
      the page paints the same on any widgetset.
    * Shot goes through IndustryDemo.Host.CaptureForm, which prefers the
      widgetset image and falls back to PrintWindow; the source blitted the
      desktop, which needs a window server and bakes the frame offset in.
    * The self test file is written here, because this port has no VCL host
      unit; the byte layout is the one LearnDemo.VclHost produced (checks, blank
      line, the scene's own report, then preview / ui / exe / client / result).
    * The preview card is composed by the stage (SavePreview), the same 1352x446
      sheet the other ports in this series write - the Delphi host built it
      inside DemoWriteSelfTest and this port has no such host.
    * Boot returns the failure count instead of ending the process, so the .lpr
      owns the exit code.
    * A --dumpui reporter was added: it prints the control tree so the
      acceptance pass can prove the layout without a viewer.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, StrUtils,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls, LCLType,
  Z.Core, Z.MemoryRaster,
  IndustryDemo.Files, IndustryDemo.Host,
  _465_FastStage;

type
  TFastForm = class(TForm)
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
    FStage: TFastStage;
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
    procedure WriteSelfTest(const AFile: string);
  public
    { the scene's rasters must be freed while Z.Core's pool is still alive }
    procedure ReleaseHeavy;
    function Shot(const AFile: string): Boolean;
    { Runs the measurements and the self test.  Returns the failure count; the
      caller decides whether the process ends, so this unit never halts. }
    function Boot(const APageArg, AOutDir: string; const ASelfTest: Boolean): Integer;
    { port only: the control tree, so the acceptance run can prove the layout
      without a viewer }
    function UiTree: string;
  end;

var
  DemoForm: TFastForm;

const
  { One place for the folder name: the .lpr boots with it and the exports use
    it, so a copied exe stays self-contained. }
  DemoOutFolder = '_465_Fast';

implementation

{$R *.lfm}

const
  ColInk = $00FAF0EB;
  ColFaint = $00C4B0A3;
  { teal, not the amber of 464: the accent is the cheapest way to say "this is
    a different demo" while the rest of the pipe stays identical }
  ColAccent = $00A8D8C0;
  ColPanel = $00271B15;
  ColRule = $004A392F;

procedure TFastForm.AddCheck(const AName: string; const AOk: Boolean;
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

procedure TFastForm.DoLayout;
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

  { the status text starts after the three buttons and may use the rest }
  lblStatus.SetBounds(472, 22, ClientWidth - 492, 20);

  LayoutKpi;
  FitContent;
end;

procedure TFastForm.LayoutKpi;
var
  I, CW, X: Integer;
  Caps, Vals: array [0 .. 4] of TLabel;
begin
  { Five equal cells across the strip under the title.  Computed, not anchored
    one by one: 1360 and 1080 then keep the same rhythm and no value clips. }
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

procedure TFastForm.FitContent;
var
  AvailW, AvailH, BW, BH: Integer;
begin
  { The pages are composed at 1440x690; the box keeps that aspect and takes the
    full width so no letterbox band is wasted and nothing is cropped. }
  AvailW := pnlBody.ClientWidth - 24;
  AvailH := pnlBody.ClientHeight - 24;
  if (AvailW < 64) or (AvailH < 64) then
      Exit;
  BW := AvailW;
  BH := Round(BW * FastDesignH / FastDesignW);
  if BH > AvailH then
    begin
      BH := AvailH;
      BW := Round(BH * FastDesignW / FastDesignH);
    end;
  pbContent.Left := 12 + (AvailW - BW) div 2;
  pbContent.Top := 12 + (AvailH - BH) div 2;
  pbContent.Width := BW;
  pbContent.Height := BH;
end;

procedure TFastForm.RefreshKpi;
var
  K: TFastKpi;
begin
  K := FStage.Kpi;
  if K.PhotoError then
    begin
      lblK1Cap.Caption := '布料照片';
      lblK1Val.Caption := '缺失';
      lblK2Cap.Caption := '';
      lblK2Val.Caption := '';
      lblK3Cap.Caption := '';
      lblK3Val.Caption := '';
      lblK4Cap.Caption := '';
      lblK4Val.Caption := '';
      lblK5Cap.Caption := '';
      lblK5Val.Caption := '';
      Exit;
    end;
  { cell 1 is the only fixed number: the budget comes from the line, not from
    the machine, so it must not be measured and it must not drift }
  lblK1Cap.Caption := '预算 · 100 m/min · 8K';
  lblK1Val.Caption := '7.4 ns';
  lblK2Cap.Caption := '第一档 · 每像素';
  lblK2Val.Caption := Format('%.1f ns', [K.NsT1]);
  lblK3Cap.Caption := '级联 · 盒内九段';
  lblK3Val.Caption := Format('%.1f ns', [K.NsCasc]);
  lblK4Cap.Caption := '流水 · 3 帧在飞';
  lblK4Val.Caption := Format('%.1f ns', [K.NsPipe]);
  lblK5Cap.Caption := '盒 / 命中 / 覆盖';
  lblK5Val.Caption := Format('%d / %d / %d', [K.Boxes, K.Hits, K.Cov]);
end;

procedure TFastForm.ApplyPage;
var
  I: Integer;
  Item: string;
begin
  if FStage = nil then
      Exit;
  FUpdating := True;
  { the list box is the rail: keep its selection on the page being shown.  The
    row marker is drawn by lstPagesDrawItem, so the item text stays plain - a
    dot appended to the caption would sit inside the text and fight the accent
    colour }
  for I := 0 to lstPages.Items.Count - 1 do
    begin
      Item := Format('%d   %s', [I + 1, FastPageNames[I]]);
      if lstPages.Items[I] <> Item then
          lstPages.Items[I] := Item;
    end;
  if lstPages.Items.Count = FastPageCount then
      lstPages.ItemIndex := FStage.Page;
  FUpdating := False;

  FStage.Layout(pbContent.Width, pbContent.Height);
  pbContent.Invalidate;
  lblSub.Caption := Format('第 %d/%d 页 · %s · 重排 %.0f ms · 带 %dx%d',
    [FStage.Page + 1, FastPageCount, FastPageNames[FStage.Page],
     FStage.PageMs, FStage.Kpi.BandW, FStage.Kpi.BandH]);
end;

procedure TFastForm.pbContentPaint(Sender: TObject);
var
  R: TRect;
begin
  if (FStage = nil) or (FStage.Bitmap = nil) then
      Exit;
  if FStage.Bitmap.Width < 2 then
      Exit;
  R := Rect(0, 0, FStage.Bitmap.Width, FStage.Bitmap.Height);
  { CopyRect instead of BitBlt: the same pixels, no device contexts to leak,
    and it works on every widgetset the framework supports }
  pbContent.Canvas.CopyRect(R, FStage.Bitmap.Canvas, R);
  { the page background is the same black as the window, so without a hairline
    the page has no visible edge where it floats in the body }
  pbContent.Canvas.Brush.Style := bsClear;
  pbContent.Canvas.Brush.Color := ColRule;
  pbContent.Canvas.FrameRect(Rect(0, 0, pbContent.Width, pbContent.Height));
end;

procedure TFastForm.FormResize(Sender: TObject);
begin
  if FUpdating then
      Exit;
  DoLayout;
  if (FStage <> nil) and (pbContent.Width > 64) and (pbContent.Height > 64) then
      ApplyPage;
end;

procedure TFastForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if FStage = nil then
      Exit;
  case Key of
    VK_UP, VK_LEFT: SetPage((FStage.Page + FastPageCount - 1) mod FastPageCount);
    VK_DOWN, VK_RIGHT: SetPage((FStage.Page + 1) mod FastPageCount);
    Ord('1') .. Ord('5'): SetPage(Key - Ord('1'));
  end;
end;

procedure TFastForm.lstPagesClick(Sender: TObject);
begin
  if FUpdating then
      Exit;
  if lstPages.ItemIndex >= 0 then
      SetPage(lstPages.ItemIndex);
end;

procedure TFastForm.lstPagesDrawItem(Control: TWinControl; Index: Integer;
  ARect: TRect; State: TOwnerDrawState);
var
  C: TCanvas;
  Sel: Boolean;
  T: string;
begin
  { the default selection bar is the system blue, which lights up like a
    foreign object on a dark bench.  Drawing the rows here keeps the rail in the
    same palette as everything else: a teal edge and teal text mark the page. }
  C := lstPages.Canvas;
  Sel := Index = lstPages.ItemIndex;
  C.Brush.Color := ColPanel;
  C.FillRect(ARect);
  if Sel then
    begin
      C.Brush.Color := $00202A26;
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
  C.TextOut(ARect.Left + 12, ARect.Top + (ARect.Height - C.TextHeight('Ag')) div 2, T);
  C.Brush.Style := bsSolid;
end;

procedure TFastForm.SetPage(const AIndex: Integer);
begin
  if FStage = nil then
      Exit;
  FStage.SetPage(AIndex);
  ApplyPage;
end;

procedure TFastForm.btnSavePageClick(Sender: TObject);
var
  F: string;
begin
  if FStage = nil then
      Exit;
  F := DemoOutFile(Format('page%d', [FStage.Page + 1]), '.png');
  FStage.SavePage(F);
  { the full path was in here once, which scrolled the status bar to the tail of
    a long folder name; the file name is what the operator needs to see }
  lblStatus.Caption := '已存 ' + ExtractFileName(F);
end;

procedure TFastForm.SaveAllPages;
var
  I: Integer;
begin
  for I := 0 to FastPageCount - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      FStage.SavePage(DemoOutFile(Format('page%d', [I + 1]), '.png'));
    end;
  FStage.SetPage(0);
  ApplyPage;
end;

procedure TFastForm.btnSaveAllClick(Sender: TObject);
begin
  if FStage = nil then
      Exit;
  SaveAllPages;
  { The page rasters are written at the size the window has right now, so a
    small window would quietly shrink the archive.  Print the size in the
    status text: the operator can see what was actually written. }
  lblStatus.Caption := Format('五页已存到 %s（每页 %dx%d）',
    [ExcludeTrailingPathDelimiter(FOutDir), FStage.Bitmap.Width,
     FStage.Bitmap.Height]);
end;

procedure TFastForm.btnAboutClick(Sender: TObject);
var
  K: TFastKpi;
  Same: string;
  AText: string;
  Dlg: TForm;
begin
  K := FStage.Kpi;
  if K.PipeSame then
      Same := '逐条一致'
  else
      Same := '不一致（要查）';
  AText :=
    '465 两档验布 · 先便宜地看一遍，再在盒子里量' + sLineBreak +
    '这个 demo 换的不是算法，是结构。' + sLineBreak + sLineBreak +
    Format('第一档：整幅 %dx%d（%.2f Mpx）只花 %.0f ms，%.1f ns/px。',
      [K.BandW, K.BandH, K.BandW * K.BandH / 1e6, K.MsT1, K.NsT1]) + sLineBreak +
    Format('级联：盒子里的九段再花 %.0f ms（合计 %.1f ns/px）。',
      [Max(0, K.MsCasc - K.MsT1), K.NsCasc]) + sLineBreak +
    Format('流水：3 帧裁切并行，每帧 %.0f ms（%.2f× 级联），命中与级联%s。',
      [K.MsPipe, K.PipeGain, Same]) + sLineBreak + sLineBreak +
    Format('盒子 %d 个，命中 %d 个，三块植入覆盖 %d/3，线 %d/%d。',
      [K.Boxes, K.Hits, K.Cov, K.Lines, K.LineTotal]) + sLineBreak +
    '五页：两档账 / 第一档 / 盒子 / 剖面 / 流水线。' + sLineBreak +
    '翻页：点右栏页名、按 1-5、或按 ↑↓←→。' + sLineBreak + sLineBreak +
    '不敢承诺：这是单机热跑三次取最小，计时噪声两成；盒子是照布上植入的真值看的，' +
    '真实产线要用干净布标定地板；牛仔和粗针织在反射光下这类门限本来就不成立。';
  { ShowMessage captions the box with the main form's title, so the about box
    would be indistinguishable from the demo window in the task switcher.  The
    LCL CreateMessageDialog takes the caption as its second argument (the VCL one
    does not), so no post-hoc Caption assignment is needed here. }
  Dlg := CreateMessageDialog(AText, '关于 465 两档验布', mtInformation, [mbOK]);
  try
    Dlg.ShowModal;
  finally
    Dlg.Free;
  end;
end;

function TFastForm.Shot(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

procedure TFastForm.WriteSelfTest(const AFile: string);
var
  L: TStringList;
  Fails: Integer;
begin
  { the byte layout LearnDemo.VclHost.DemoWriteSelfTest produced, so the file is
    comparable with the reference line for line }
  Fails := FFail;
  L := TStringList.Create;
  try
    L.Text := FChecks.Text;
    L.Add('');
    L.Add(FStage.Report);
    if Pos('TOTAL_FAIL', FStage.Report) = 0 then
      begin
        L.Add('TOTAL_FAIL=' + IntToStr(Fails));
        if Fails = 0 then L.Add('result=PASS') else L.Add('result=FAIL');
      end;
    L.Add('preview=' + DemoOutFile('preview', '.png'));
    L.Add('ui=' + DemoOutFile('ui', '.jpg'));
    L.Add('exe=' + ParamStr(0));
    L.Add(Format('client=%dx%d', [ClientWidth, ClientHeight]));
    if Fails = 0 then L.Add('result=PASS') else L.Add('result=FAIL');
    L.SaveToFile(AFile);
  finally
    L.Free;
  end;
end;

procedure TFastForm.RunSelfTest;
var
  I, Fail0: Integer;
  K: TFastKpi;
  F: string;
begin
  Fail0 := FFail;
  K := FStage.Kpi;
  { the photograph travels beside the executable in this port, not in RCDATA }
  AddCheck('photo', not K.PhotoError, 'cloth photograph beside the exe');
  AddCheck('band', (K.BandW = 8192) and (K.BandH >= 224),
    Format('band %dx%d', [K.BandW, K.BandH]));
  AddCheck('tier1', (K.NsT1 > 2) and (K.NsT1 < 60),
    Format('%.1f ns/px, %.0f ms', [K.NsT1, K.MsT1]));
  AddCheck('cascade', (K.MsCasc > K.MsT1) and (K.NsCasc < 160),
    Format('%.1f ns/px, %.0f ms (must exceed tier one)', [K.NsCasc, K.MsCasc]));
  AddCheck('boxes', K.Boxes >= 3, Format('%d boxes reported', [K.Boxes]));
  AddCheck('hits', K.Hits >= 1, Format('%d hits from inside', [K.Hits]));
  AddCheck('covered', K.Cov >= 2,
    Format('%d/3 planted faults inside a box', [K.Cov]));
  AddCheck('lines', (K.Lines >= 1) and (K.LineTotal >= 1),
    Format('%d/%d planted lines', [K.Lines, K.LineTotal]));
  AddCheck('pipeline', (K.MsPipe > 0) and (K.NsPipe <= K.NsCasc),
    Format('%.1f ns/px, %.0f ms, %.2fx of cascade',
      [K.NsPipe, K.MsPipe, K.PipeGain]));
  AddCheck('pipe-same', K.PipeSame, 'the overlap does not move a detector');
  AddCheck('scene-check', Pos('TOTAL_FAIL=0', FStage.Report) > 0,
    'the scene''s own ten checks');

  for I := 0 to FastPageCount - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);
      AddCheck('page' + IntToStr(I + 1), FileExists(F) and
        (FStage.Bitmap.Width = pbContent.Width) and
        (FStage.Bitmap.Height = pbContent.Height),
        Format('%dx%d %s', [FStage.Bitmap.Width, FStage.Bitmap.Height,
          FastPageNames[I]]));
    end;
  FStage.SetPage(0);
  ApplyPage;

  { the capture needs a mapped window: --selftest used to run off screen and the
    shot came back empty, which the check then reported as a failure }
  if not Visible then
    begin
      Show;
      Application.ProcessMessages;
      Sleep(200);
      Application.ProcessMessages;
    end;
  Repaint;
  Update;

  AddCheck('ui-shot', Shot(DemoOutFile('ui', '.jpg')),
    'client area, widgetset capture');

  FStage.SavePreview(DemoOutFile('preview', '.png'));
  EvidenceNote('preview written=' +
    BoolToStr(FileExists(DemoOutFile('preview', '.png')), True));

  WriteSelfTest(DemoOutFile('selftest', '.txt'));
  if FFail - Fail0 > 0 then
      EvidenceNote(Format('selftest fail=%d', [FFail - Fail0]))
  else
      EvidenceNote('selftest result=PASS fail=0');
end;

procedure TFastForm.ReleaseHeavy;
begin
  FreeAndNil(FStage);
end;

function TFastForm.Boot(const APageArg, AOutDir: string;
  const ASelfTest: Boolean): Integer;
var
  P, I: Integer;
begin
  FOutDir := AOutDir;

  FStage := TFastStage.Create;
  RefreshKpi;

  FUpdating := True;
  lstPages.Items.Clear;
  for I := 0 to FastPageCount - 1 do
      lstPages.Items.Add(Format('%d   %s', [I + 1, FastPageNames[I]]));
  FUpdating := False;

  P := StrToIntDef(APageArg, 1) - 1;
  if (P < 0) or (P >= FastPageCount) then
      P := 0;
  FStage.SetPage(P);
  ApplyPage;
  { no control takes the focus at start up: a dotted focus ring on the list box
    or on the first export button reads as a selection that is not there }
  ActiveControl := nil;

  Result := 0;
  if ASelfTest then
    begin
      Repaint;
      Update;
      Application.ProcessMessages;
      RunSelfTest;
      Result := FFail;
      ReleaseHeavy;
    end;
end;

procedure TFastForm.FormCreate(Sender: TObject);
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

  lblTitle.Caption := '465  两档验布：先便宜地看一遍，再在盒子里量';
  lblTitle.Font.Size := 18;
  lblTitle.Font.Style := [fsBold];
  lblTitle.Font.Color := ColAccent;
  lblSub.Font.Size := 10;
  lblSub.Font.Color := ColFaint;

  { the caption row is one size down and muted, the value row is the number a
    reader came for; only three of the five values carry the accent, because
    the budget and the box count are reference, not achievement }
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
  lblK2Val.Font.Color := ColAccent;
  lblK3Val.Font.Color := ColAccent;
  lblK4Val.Font.Color := ColAccent;

  lblRailCap.Caption := '五页';
  lblRailCap.Font.Size := 9;
  lblRailCap.Font.Color := ColFaint;

  lstPages.Color := ColPanel;
  lstPages.Font.Size := 11;
  lstPages.Font.Color := ColInk;
  lstPages.ItemHeight := 40;
  lstPages.BorderStyle := bsNone;
  lstPages.IntegralHeight := False;
  { The list is the only tab stop otherwise, and the LCL gives it the focus when
    the window is mapped; a focused TListBox draws its dotted focus rectangle
    over the owner drawn row, which shows up as a white box on a dark rail.  It
    is a mouse target here - the form keeps KeyPreview and does the paging. }
  lstPages.TabStop := False;

  btnSavePage.Caption := '存本页 PNG';
  btnSaveAll.Caption := '存五页 PNG';
  btnAbout.Caption := '这个演示讲什么';
  btnSavePage.Font.Size := 10;
  btnSaveAll.Font.Size := 10;
  btnAbout.Font.Size := 10;
  { the buttons are mouse targets in an instrument, not tab stops }
  btnSavePage.TabStop := False;
  btnSaveAll.TabStop := False;
  btnAbout.TabStop := False;

  lblStatus.Caption := '';
  lblStatus.Font.Size := 9;
  lblStatus.Font.Color := ColFaint;
  { AutoSize would shrink the empty label to 1x1 at start up and then let a long
    export message grow past the window edge; the fixed box clips instead }
  lblStatus.AutoSize := False;

  DoLayout;
  FUpdating := False;
  ActiveControl := nil;
end;

procedure TFastForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
  FreeAndNil(FChecks);
end;

procedure DumpTree(const AParent: TWinControl; const AList: TStringList);

  procedure Put(const AControl: TControl);
  begin
    AList.Add(Format('%s %s  L%d T%d W%d H%d',
      [AControl.ClassName, AControl.Name, AControl.Left, AControl.Top,
       AControl.Width, AControl.Height]));
  end;

var
  I: Integer;
begin
  for I := 0 to AParent.ControlCount - 1 do
    begin
      Put(AParent.Controls[I]);
      if AParent.Controls[I] is TWinControl then
          DumpTree(TWinControl(AParent.Controls[I]), AList);
    end;
end;

function TFastForm.UiTree: string;
var
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    DumpTree(Self, L);
    Result := L.Text;
  finally
    L.Free;
  end;
end;

end.
