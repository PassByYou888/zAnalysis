unit _464_LineForm;

{

  464 - the window.

  The numbers are TLineRateScene's (author's code); the pipe is TLineStage's.
  This unit is the human part and it deliberately does not look like the 463
  window: the page names run down a left rail (a throughput demo reads like a
  bench instrument, not like a deck), the five measured vitals sit in a strip
  along the bottom, and the page itself gets the whole middle.

  Ported from S:\Industry_Demo\_464_LineRate\_464_LineForm.pas.  What changed:

    * The five rail buttons are designed in _464_LineForm.lfm instead of being
      created at run time.  Same geometry, same captions, same click handlers -
      only the place they are declared moves, because a form is designed in the
      form file in this series, not assembled in code.
    * pbContentPaint blits with TCanvas.CopyRect instead of a Win32 BitBlt, so
      the page paints the same on any widgetset.
    * Shot goes through IndustryDemo.Host.CaptureForm, which prefers the
      widgetset image and falls back to PrintWindow; the source blitted the
      desktop, which needs a window server and bakes the frame offset in.
    * The photo line in the self test says where the photograph really is: it
      travels beside the executable as <exe>_photos_plain_white.jpg, where the
      scene reads it, not in RCDATA as the Delphi build of this demo had it.
      Everything else about that check is unchanged.
    * The self test file is written here rather than by LearnDemo.VclHost,
      because this port has no VCL host unit; the bytes are the ones that unit
      produced (Guard text, result line, three artifact lines, client size).
    * System.* / Vcl.* / Winapi.* became plain unit names.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, StrUtils,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls, Buttons,
  LCLType,
  Z.Core, Z.MemoryRaster,
  IndustryDemo.Files, IndustryDemo.Host,
  _464_LineStage;

type
  TLineForm = class(TForm)
    pnlHead: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lblBudget: TLabel;
    pnlRail: TPanel;
    pnlRailFoot: TPanel;
    btnSavePage: TButton;
    btnSaveAll: TButton;
    btnAbout: TButton;
    pnlKpi: TPanel;
    k1: TPanel;
    lblK1Cap: TLabel;
    lblK1Val: TLabel;
    k2: TPanel;
    lblK2Cap: TLabel;
    lblK2Val: TLabel;
    k3: TPanel;
    lblK3Cap: TLabel;
    lblK3Val: TLabel;
    k4: TPanel;
    lblK4Cap: TLabel;
    lblK4Val: TLabel;
    k5: TPanel;
    lblK5Cap: TLabel;
    lblK5Val: TLabel;
    pnlBody: TPanel;
    pbContent: TPaintBox;
    pg1: TSpeedButton;
    pg2: TSpeedButton;
    pg3: TSpeedButton;
    pg4: TSpeedButton;
    pg5: TSpeedButton;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure pbContentPaint(Sender: TObject);
    procedure PageButtonClick(Sender: TObject);
    procedure btnSavePageClick(Sender: TObject);
    procedure btnSaveAllClick(Sender: TObject);
    procedure btnAboutClick(Sender: TObject);
  private
    FStage: TLineStage;
    FOutDir: string;
    FPageButtons: array [0 .. LinePageCount - 1] of TSpeedButton;
    FChecks: TStringList;
    FFail: Integer;
    FUpdating: Boolean;
    procedure BindRail;
    procedure LayoutKpi;
    procedure FitContent;
    procedure ApplyPage;
    procedure SetPage(const AIndex: Integer);
    procedure RefreshKpi;
    procedure AddCheck(const AName: string; const AOk: Boolean; const ADetail: string);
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
  DemoForm: TLineForm;

const
  { One place for the folder name: a copied exe stays self-contained. }
  DemoOutFolder = '_464_LineRate';

implementation

{$R *.lfm}

const
  ColInk = $00FAF0EB;
  ColFaint = $00C4B0A3;
  ColAccent = $00FFB45F;
  ColPanel = $00271B15;
  ColRule = $004A392F;

procedure TLineForm.AddCheck(const AName: string; const AOk: Boolean;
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

procedure TLineForm.BindRail;
begin
  { The five buttons are in the .lfm; only their captions are assigned here,
    because the captions are data - the page names live in _464_LineStage, one
    source of truth for the rail and for the pages. }
  FPageButtons[0] := pg1;
  FPageButtons[1] := pg2;
  FPageButtons[2] := pg3;
  FPageButtons[3] := pg4;
  FPageButtons[4] := pg5;
  pg1.Caption := '1  ' + LinePageNames[0];
  pg2.Caption := '2  ' + LinePageNames[1];
  pg3.Caption := '3  ' + LinePageNames[2];
  pg4.Caption := '4  ' + LinePageNames[3];
  pg5.Caption := '5  ' + LinePageNames[4];
end;

procedure TLineForm.LayoutKpi;
var
  I, W, Col: Integer;
  P: TPanel;
begin
  { Five equal cells across the bottom strip; computed so 1360 and 1080 keep
    the same proportions and the values never clip. }
  W := pnlKpi.ClientWidth - 24;
  Col := W div 5;
  for I := 0 to 4 do
    begin
      case I of
        0: P := k1;
        1: P := k2;
        2: P := k3;
        3: P := k4;
      else
        P := k5;
      end;
      P.Left := 12 + I * Col;
      P.Top := 12;
      P.Width := Col - 8;
      P.Height := 54;
    end;
end;

procedure TLineForm.FitContent;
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
  BH := Round(BW * LineDesignH / LineDesignW);
  if BH > AvailH then
    begin
      BH := AvailH;
      BW := Round(BH * LineDesignW / LineDesignH);
    end;
  pbContent.Left := 12 + (AvailW - BW) div 2;
  { the page is width bound, so its height never fills the body; centring splits
    the leftover into two equal bands, which reads as a slide on a bench instead
    of a gap that might be a bug }
  pbContent.Top := 12 + (AvailH - BH) div 2;
  pbContent.Width := BW;
  pbContent.Height := BH;
end;

procedure TLineForm.RefreshKpi;
var
  K: TLineKpi;
begin
  K := FStage.Kpi;
  if K.PhotoError then
    begin
      lblK1Val.Caption := '缺图';
      lblBudget.Caption := '布料照片缺失';
      Exit;
    end;
  lblK1Val.Caption := Format('%.0f Mpx/s', [K.BudgetMpx]);
  lblK2Val.Caption := Format('%.0f ms', [K.MsWhole]);
  lblK3Val.Caption := Format('%.0f ms', [K.MsStrips8]);
  lblK4Val.Caption := Format('%.1f m/min', [K.MPerMin]);
  lblK5Val.Caption := Format('%.0f×', [K.GapX]);
  { The head used to repeat the budget and the gap; both are already in the
    bottom strip where they are labelled, so this label stays empty - two copies
    of the same number is how a reader stops trusting either. }
  lblBudget.Caption := '';
end;

procedure TLineForm.ApplyPage;
var
  I: Integer;
begin
  if FStage = nil then
      Exit;
  for I := 0 to LinePageCount - 1 do
    if FPageButtons[I] <> nil then
      begin
        FPageButtons[I].Down := I = FStage.Page;
        FPageButtons[I].Font.Style := [];
        if I = FStage.Page then
          begin
            FPageButtons[I].Font.Style := [fsBold];
            FPageButtons[I].Font.Color := ColAccent;
          end
        else
            FPageButtons[I].Font.Color := ColInk;
      end;
  FStage.Layout(pbContent.Width, pbContent.Height);
  pbContent.Invalidate;
  lblSub.Caption := Format('第 %d/%d 页 · %s · 重排 %.0f ms · 8192x224 段一次测量 %.0f ms',
    [FStage.Page + 1, LinePageCount, LinePageNames[FStage.Page],
     FStage.PageMs, FStage.Kpi.MsWhole]);
end;

procedure TLineForm.pbContentPaint(Sender: TObject);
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
  { the page background is the same black as the bench, so without a hairline
    the page has no visible edge where it floats in the body }
  pbContent.Canvas.Brush.Style := bsClear;
  pbContent.Canvas.Brush.Color := ColRule;
  pbContent.Canvas.FrameRect(Rect(0, 0, pbContent.Width, pbContent.Height));
end;

procedure TLineForm.FormResize(Sender: TObject);
begin
  if FUpdating then
      Exit;
  LayoutKpi;
  FitContent;
  if (FStage <> nil) and (pbContent.Width > 64) and (pbContent.Height > 64) then
      ApplyPage;
end;

procedure TLineForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if FStage = nil then
      Exit;
  case Key of
    VK_UP, VK_LEFT: SetPage((FStage.Page + LinePageCount - 1) mod LinePageCount);
    VK_DOWN, VK_RIGHT: SetPage((FStage.Page + 1) mod LinePageCount);
    Ord('1') .. Ord('5'): SetPage(Key - Ord('1'));
  end;
end;

procedure TLineForm.PageButtonClick(Sender: TObject);
begin
  if Sender is TSpeedButton then
      SetPage(TSpeedButton(Sender).Tag);
end;

procedure TLineForm.SetPage(const AIndex: Integer);
begin
  if FStage = nil then
      Exit;
  FStage.SetPage(AIndex);
  ApplyPage;
end;

procedure TLineForm.btnSavePageClick(Sender: TObject);
var
  F: string;
begin
  if FStage = nil then
      Exit;
  F := DemoOutFile(Format('page%d', [FStage.Page + 1]), '.png');
  FStage.SavePage(F);
  lblSub.Caption := '已存 ' + ExtractFileName(F);
end;

procedure TLineForm.SaveAllPages;
var
  I: Integer;
begin
  for I := 0 to LinePageCount - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      FStage.SavePage(DemoOutFile(Format('page%d', [I + 1]), '.png'));
    end;
  FStage.SetPage(0);
  ApplyPage;
end;

procedure TLineForm.btnSaveAllClick(Sender: TObject);
begin
  if FStage = nil then
      Exit;
  SaveAllPages;
  lblSub.Caption := '五页已存到 ' + DemoExeDir;
end;

procedure TLineForm.btnAboutClick(Sender: TObject);
var
  K: TLineKpi;
begin
  K := FStage.Kpi;
  ShowMessage(
    '464 验布吞吐 · 一条线的像素预算' + sLineBreak +
    '这个 demo 不找疵点，只算一笔账。' + sLineBreak + sLineBreak +
    Format('预算：100 m/min、0.1 mm/px、8192 px 宽 ⇒ 每像素 7.4 ns，%.0f Mpx/s。',
      [K.BudgetMpx]) + sLineBreak +
    Format('本机：八条 128 px 边带并行，%.2f Mpx/s，折成布速 %.1f m/min，差 %.0f 倍。',
      [K.MeasuredMpx, K.MPerMin, K.GapX]) + sLineBreak + sLineBreak +
    '五页：预算 / 趟数（九段实测）/ 切条（边带拼接的代价）/ 一条线（m/min 换算）/ 落地。' + sLineBreak +
    '翻页：点左栏页名、按 1-5、或按 ↑↓←→。' + sLineBreak + sLineBreak +
    '不敢承诺：本机单核实测换算的布速不是产线节拍；切条会切碎稀路，必须在拼接层归约；' +
    '换一台机器这些数字就变，所以每次启动都重测一遍。');
end;

function TLineForm.Shot(const AFile: string): Boolean;
begin
  Result := CaptureForm(Self, AFile);
end;

procedure TLineForm.WriteSelfTest(const AFile: string);
var
  L: TStringList;
  Fails: Integer;
begin
  Fails := FFail;
  L := TStringList.Create;
  try
    L.Text := FChecks.Text;
    L.Add('');
    { the scene's report already ends with its own TOTAL_FAIL and result lines;
      only a missing/photoless report needs them added here }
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

procedure TLineForm.RunSelfTest;
var
  I, Fail0: Integer;
  K: TLineKpi;
  F: string;
begin
  Fail0 := FFail;
  K := FStage.Kpi;
  AddCheck('photo', not K.PhotoError, 'cloth photograph beside the exe');
  AddCheck('budget', Abs(K.BudgetMpx - 137) < 1,
    Format('%.0f Mpx/s at 100 m/min, 0.1 mm/px, 8192 px', [K.BudgetMpx]));
  AddCheck('band-whole', (K.MsWhole > 100) and (K.MsWhole < 60000),
    Format('8192x224 one piece %.0f ms', [K.MsWhole]));
  AddCheck('band-strips', (K.MsStrips8 > 0) and (K.MsStrips8 < K.MsWhole),
    Format('eight strips %.0f ms, speed-up %.2fx', [K.MsStrips8, K.MsWhole / K.MsStrips8]));
  AddCheck('cloth-speed', (K.MPerMin > 0.05) and (K.MPerMin < 50),
    Format('%.2f m/min measured', [K.MPerMin]));
  AddCheck('gap', K.GapX > 1, Format('%.0fx short of the budget', [K.GapX]));

  for I := 0 to LinePageCount - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);
      AddCheck('page' + IntToStr(I + 1), FileExists(F) and
        (FStage.Bitmap.Width = pbContent.Width) and
        (FStage.Bitmap.Height = pbContent.Height),
        Format('%dx%d %s', [FStage.Bitmap.Width, FStage.Bitmap.Height,
          LinePageNames[I]]));
    end;
  FStage.SetPage(0);
  ApplyPage;

  { the capture needs a mapped window: --selftest used to run off screen and
    the shot came back empty, which the check then reported as a failure }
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

procedure TLineForm.ReleaseHeavy;
begin
  FreeAndNil(FStage);
end;

function TLineForm.Boot(const APageArg, AOutDir: string;
  const ASelfTest: Boolean): Integer;
var
  P: Integer;
begin
  FOutDir := AOutDir;
  FStage := TLineStage.Create;
  RefreshKpi;

  P := StrToIntDef(APageArg, 1) - 1;
  if (P < 0) or (P >= LinePageCount) then
      P := 0;
  FStage.SetPage(P);
  ApplyPage;
  { no control takes the focus at start up: a dotted focus ring on the first
    export button reads as a selection that is not there }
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

procedure TLineForm.FormCreate(Sender: TObject);
begin
  FChecks := TStringList.Create;
  FFail := 0;
  FUpdating := True;
  BindRail;
  LayoutKpi;
  FitContent;
  FUpdating := False;
  ActiveControl := nil;
end;

procedure TLineForm.FormDestroy(Sender: TObject);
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

function TLineForm.UiTree: string;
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
