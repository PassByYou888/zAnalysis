unit _463_FabForm;

{

  463 - the window.

  Everything that measures cloth lives in TFabricScene (author's code, see
  _463_FabricScene.pas) and everything that connects it to a window lives in
  TFabStage.  This unit is only the human part: a top bar with the six page
  tabs, a strip of four numbers the pages also print, one paint box that shows
  the page, and a bottom bar with the two exports.

  The page is drawn by the scene into a raster at exactly the paint box size,
  then blitted 1:1.  No stretching: the scene lays out against the real size, so
  text stays crisp at 1360x900 and at 1080x700.

  Ported from S:\Industry_Demo\_463_FabricDefect\_463_FabForm.pas (VCL).  What
  the port had to change, and nothing else:

    * Vcl.Imaging.jpeg is gone: IndustryDemo.Host.CaptureForm writes the same
      quality jpeg through TFPMemoryImage, because this LCL install has no Jpeg
      unit.
    * Winapi.Windows / Messages are gone with the screen BitBlt; the widgetset
      paints the form on request, so no desktop has to sit on top of anything.
    * pbContentPaint blits through Canvas.Draw instead of BitBlt between two
      device handles: same 1:1 copy, no handle to leak on a non-Windows build.
    * pnlBody carried BorderWidth = 16 in the .dfm; LCL's TPanel does not inset
      its client area for that, so the paint box carries the same 16 px through
      AlignWithMargins + BorderSpacing and lands on the identical rectangle.
    * The six page tabs are still created in code, as in the source: their count
      and their captions come from _463_FabStage, and the .lfm cannot know them.

}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, StrUtils, Types,
  Graphics, Controls, Forms, Dialogs, StdCtrls, ExtCtrls, Buttons, LCLType,
  Z.Core, Z.MemoryRaster,
  IndustryDemo.Files, IndustryDemo.Host,
  _463_FabStage;

type
  TFabForm = class(TForm)
    pnlTop: TPanel;
    lblTitle: TLabel;
    lblSub: TLabel;
    pnlPages: TPanel;
    btnPrev: TSpeedButton;
    btnNext: TSpeedButton;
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
    pnlBody: TPanel;
    pbContent: TPaintBox;
    pnlBottom: TPanel;
    lblStatus: TLabel;
    btnSavePage: TButton;
    btnSaveAll: TButton;
    btnAbout: TButton;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure pbContentPaint(Sender: TObject);
    procedure PageButtonClick(Sender: TObject);
    procedure btnPrevClick(Sender: TObject);
    procedure btnNextClick(Sender: TObject);
    procedure btnSavePageClick(Sender: TObject);
    procedure btnSaveAllClick(Sender: TObject);
    procedure btnAboutClick(Sender: TObject);
  private
    FStage: TFabStage;
    FOutDir: string;
    FPageButtons: array [0 .. FabPageCount - 1] of TSpeedButton;
    FChecks: TStringList;
    FFail: Integer;
    FUpdating: Boolean;
    procedure BuildPageButtons;
    procedure LayoutKpi;
    procedure ApplyPage;
    procedure SetPage(const AIndex: Integer);
    procedure RefreshKpi;
    procedure AddCheck(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure RunSelfTest;
    procedure SaveAllPages;
  public
    { The scene's rasters must be freed while Z.Core's pool is still alive; the
      widgetset teardown runs after unit finalisation and would touch freed
      memory. }
    procedure ReleaseHeavy;
    { Captures the client area.  The port takes the same capture every other
      demo here takes - the widgetset paints the form on request - rather than
      the source's desktop blit, which needs the window to be on top. }
    function Shot(const AFile: string): Boolean;
    procedure Boot(const APageArg, AOutDir: string; const ASelfTest: Boolean);
    function FaultCount: Integer;
    function ReportText: string;
    { port only: the control tree, so the acceptance run can prove the layout
      without a viewer }
    function UiTree: string;
  end;

var
  FabForm463: TFabForm;

const
  { One place for the folder name: the .lpr boots with it and the exports use
    it, so a copied exe stays self-contained. }
  DemoOutFolder = '_463_FabricDefect';

implementation

{$R *.lfm}

const
  ColPaper = $001A120E;   { the deck's own background, so the page sits flush }
  ColInk = $00FAF0EB;
  ColFaint = $00C4B0A3;
  ColRule = $004A392F;
  ColAccent = $004CB0FF;     { the deck's amber, used for the page in view }

procedure TFabForm.AddCheck(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
      FChecks.Add('PASS  ' + AName.PadRight(24) + ADetail)
  else
    begin
      FChecks.Add('FAIL  ' + AName.PadRight(24) + ADetail);
      Inc(FFail);
    end;
end;

procedure TFabForm.BuildPageButtons;
var
  I: Integer;
  B: TSpeedButton;
begin
  { The six tabs are real controls created once from code because their count
    and their captions come from _463_FabStage; their look and their anchors are set
    here, not in the paint routine. }
  for I := 0 to FabPageCount - 1 do
    begin
      B := TSpeedButton.Create(Self);
      B.Parent := pnlPages;
      B.Width := 62;
      B.Height := 26;
      B.Left := 4 + I * 64;
      B.Top := 19;
      B.Flat := True;
      B.Caption := IntToStr(I + 1) + ' ' + FabPageNames[I];
      B.Font.Name := 'Microsoft YaHei UI';
      B.Font.Size := 9;
      B.Font.Color := ColInk;
      B.Name := 'Page' + IntToStr(I + 1);
      B.Tag := I;
      B.OnClick := @PageButtonClick;
      FPageButtons[I] := B;
    end;
end;

procedure TFabForm.LayoutKpi;
var
  I, W, Col: Integer;
  P: TPanel;
begin
  { Four equal cells; computed rather than anchored so 1080 and 1360 both keep
    the same proportions and the long value strings never clip. }
  W := pnlKpi.ClientWidth - 24;
  Col := W div 4;
  for I := 0 to 3 do
    begin
      case I of
        0: P := k1;
        1: P := k2;
        2: P := k3;
      else
        P := k4;
      end;
      P.Left := 12 + I * Col;
      P.Top := 10;
      P.Width := Col - 8;
      P.Height := 62;
    end;
end;

procedure TFabForm.RefreshKpi;
var
  K: TFabKpi;
begin
  K := FStage.Kpi;
  if K.PhotoError then
    begin
      lblK1Val.Caption := '缺图';
      lblK2Val.Caption := '—';
      lblK3Val.Caption := '—';
      lblK4Val.Caption := '—';
      Exit;
    end;
  lblK1Val.Caption := Format('%d / %d', [K.ClothHit, K.ClothTotal]);
  lblK2Val.Caption := IntToStr(K.Points);
  lblK3Val.Caption := IntToStr(K.FalseAlarms);
  lblK4Val.Caption := Format('%d ms', [K.FrameMs]);
  lblK1Cap.Caption := '五块布·植入洞检出';
  lblK2Cap.Caption := '整帧证据积分（四分制口径）';
  lblK3Cap.Caption := '五块干净布误报合计';
  lblK4Cap.Caption := '单帧耗时 800x533 纯 CPU';
end;

procedure TFabForm.ApplyPage;
var
  I: Integer;
begin
  if FStage = nil then
      Exit;
  for I := 0 to FabPageCount - 1 do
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
  lblStatus.Caption := Format('第 %d/%d 页 · %s · 重排 %d ms · 检测 %d 处',
    [FStage.Page + 1, FabPageCount, FabPageNames[FStage.Page],
     Round(FStage.PageMs), FStage.Kpi.Hits]);
end;

procedure TFabForm.pbContentPaint(Sender: TObject);
begin
  if (FStage = nil) or (FStage.Bitmap = nil) then
      Exit;
  if FStage.Bitmap.Width < 2 then
      Exit;
  { 1:1 copy of the raster the scene just composed at exactly this size }
  pbContent.Canvas.Draw(0, 0, FStage.Bitmap);
end;

procedure TFabForm.FormResize(Sender: TObject);
begin
  if FUpdating then
      Exit;
  LayoutKpi;
  pnlPages.Left := ClientWidth - pnlPages.Width;
  { pbContent is alClient with 16 px margins, so the widgetset owns its
    rectangle: the page is composed at exactly the box size, which is what the
    Delphi build did and what makes the saved pages 1328x678 at 1360x900. }
  if (FStage <> nil) and (pbContent.Width > 64) and (pbContent.Height > 64) then
      ApplyPage;
end;

procedure TFabForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  case Key of
    VK_LEFT:  btnPrevClick(nil);
    VK_RIGHT: btnNextClick(nil);
    Ord('1') .. Ord('6'): SetPage(Key - Ord('1'));
  end;
end;

procedure TFabForm.PageButtonClick(Sender: TObject);
begin
  SetPage((Sender as TSpeedButton).Tag);
end;

procedure TFabForm.btnPrevClick(Sender: TObject);
begin
  SetPage((FStage.Page + FabPageCount - 1) mod FabPageCount);
end;

procedure TFabForm.btnNextClick(Sender: TObject);
begin
  SetPage((FStage.Page + 1) mod FabPageCount);
end;

procedure TFabForm.SetPage(const AIndex: Integer);
begin
  if FStage = nil then
      Exit;
  FStage.SetPage(AIndex);
  ApplyPage;
end;

procedure TFabForm.btnSavePageClick(Sender: TObject);
var
  F: string;
begin
  if FStage = nil then
      Exit;
  F := DemoOutFile(Format('page%d', [FStage.Page + 1]), '.png');
  FStage.SavePage(F);
  EvidenceNote('export ' + ExtractFileName(F));
  lblStatus.Caption := '已存 ' + F;
end;

procedure TFabForm.SaveAllPages;
var
  I: Integer;
  F: string;
begin
  for I := 0 to FabPageCount - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);
    end;
  FStage.SetPage(0);
  ApplyPage;
end;

procedure TFabForm.btnSaveAllClick(Sender: TObject);
begin
  if FStage = nil then
      Exit;
  SaveAllPages;
  EvidenceNote('export page1..page6');
  lblStatus.Caption := '六页已存到 ' + FOutDir;
end;

procedure TFabForm.btnAboutClick(Sender: TObject);
begin
  ShowMessage(
    '463 布料表面疵点 · 六页' + sLineBreak +
    '把行业五十个疵点名压成八个物理量、八个通用算子、一套常数。' + sLineBreak + sLineBreak +
    '数字由本程序在启动时从十张真实布面照片算出，没有一个是手填的。' + sLineBreak +
    '单帧 800x533 纯 Pascal、CPU 单线程、无模型。' + sLineBreak + sLineBreak +
    '页：一图 / 谱系 / 八算 / 同门限 / 极限 / 落地' + sLineBreak +
    '翻页：点上方页签、按 1-6、或按 ←/→。' + sLineBreak +
    '导出：存本页 PNG、存六页 PNG。' + sLineBreak + sLineBreak +
    '不敢承诺：常数只在一段采样密度内成立；棉结与丝线交叉在 0.25 mm/px 分不开；' +
    '本程序给候选位置与分族，定等要人签名。');
  EvidenceNote('about shown');
end;

procedure TFabForm.RunSelfTest;
var
  I, Fail0: Integer;
  F: string;
  K: TFabKpi;
  Png: Boolean;
  Guard: TStringList;
begin
  Fail0 := FFail;
  K := FStage.Kpi;
  { The source said "10 photographs from RCDATA" because that build carried
    them inside the executable.  This build reads the same ten files from beside
    the exe, so the line says what actually happened. }
  AddCheck('photos', not K.PhotoError,
    IfThen(K.PhotoError, 'no photographs beside the exe',
      '10 photographs beside the exe'));
  AddCheck('frame', (K.Hits > 0) and (K.Points > 0),
    Format('hits %d, points %d', [K.Hits, K.Points]));
  AddCheck('cloth-detect', (K.ClothHit = 5) and (K.ClothTotal = 6),
    Format('%d of %d clean cloths, planted hole', [K.ClothHit, K.ClothTotal]));
  AddCheck('false-alarms', K.FalseAlarms = 9,
    Format('%d over five clean cloths', [K.FalseAlarms]));
  AddCheck('frame-time', (K.FrameMs > 100) and (K.FrameMs < 4000),
    Format('%d ms at 800x533', [K.FrameMs]));

  { every page must produce a picture at the client size, and the raster must
    match the paint box or the blit would crop }
  Png := True;
  for I := 0 to FabPageCount - 1 do
    begin
      FStage.SetPage(I);
      ApplyPage;
      F := DemoOutFile(Format('page%d', [I + 1]), '.png');
      FStage.SavePage(F);
      if not FileExists(F) then
          Png := False;
      AddCheck('page' + IntToStr(I + 1), FileExists(F) and
        (FStage.Bitmap.Width = pbContent.Width) and
        (FStage.Bitmap.Height = pbContent.Height),
        Format('%dx%d %s', [FStage.Bitmap.Width, FStage.Bitmap.Height,
          FabPageNames[I]]));
    end;
  FStage.SetPage(0);
  ApplyPage;

  { the shot is taken here, before the report is written, so the report can say
    whether it worked instead of promising a capture that never happened }
  AddCheck('ui-shot', Shot(DemoOutFile('ui', '.jpg')),
    'client area, widgetset capture');

  Guard := TStringList.Create;
  try
    Guard.Text := FChecks.Text;
    Guard.Add('');
    Guard.Add(FStage.Report);
    if Pos('TOTAL_FAIL', FStage.Report) = 0 then
        Guard.Add('TOTAL_FAIL=' + IntToStr(FFail - Fail0));
    Guard.SaveToFile(DemoOutFile('selftest', '.txt'));
  finally
    Guard.Free;
  end;
  EvidenceNote(Format('selftest fail=%d', [FFail - Fail0]));
end;

function TFabForm.Shot(const AFile: string): Boolean;
begin
  Result := False;
  if not Visible then
      Exit;
  Repaint;
  Update;
  Application.ProcessMessages;
  Sleep(120);
  Application.ProcessMessages;
  { the same capture path every port uses }
  Result := CaptureForm(Self, AFile);
end;

procedure TFabForm.ReleaseHeavy;
begin
  { The scene's rasters must be freed while Z.Core's pool is still alive; the
    widgetset teardown would touch freed memory. }
  FreeAndNil(FStage);
end;

procedure TFabForm.Boot(const APageArg, AOutDir: string; const ASelfTest: Boolean);
var
  P: Integer;
begin
  FOutDir := AOutDir;
  ForceDirectories(FOutDir);
  { One log per run, beside the exe, opened before anything can fail: every
    later EvidenceNote lands in it, including the export and click lines. }
  EvidenceBegin('463 fabric defect');

  FStage := TFabStage.Create;
  RefreshKpi;

  P := StrToIntDef(APageArg, 1) - 1;
  if (P < 0) or (P >= FabPageCount) then
      P := 0;
  FStage.SetPage(P);
  ApplyPage;

  if ASelfTest then
    begin
      Repaint;
      Update;
      Application.ProcessMessages;
      RunSelfTest;
      ReleaseHeavy;
    end;
end;

procedure TFabForm.FormCreate(Sender: TObject);
begin
  FChecks := TStringList.Create;
  FFail := 0;
  FUpdating := True;
  BuildPageButtons;
  LayoutKpi;
  FUpdating := False;
  Font.Name := 'Microsoft YaHei UI';
end;

procedure TFabForm.FormDestroy(Sender: TObject);
begin
  ReleaseHeavy;
  FreeAndNil(FChecks);
end;

function TFabForm.FaultCount: Integer;
begin
  Result := FFail;
end;

function TFabForm.ReportText: string;
begin
  if FStage = nil then
    Result := ''
  else
    Result := FStage.Report;
end;

function TFabForm.UiTree: string;
var
  I: Integer;
  C: TControl;
  L: TStringList;
begin
  { One line per control, name and geometry: the same shape the other ports
    dump, so one reader serves them all. }
  L := TStringList.Create;
  try
    L.Add(Format('form %dx%d', [ClientWidth, ClientHeight]));
    for I := 0 to ComponentCount - 1 do
      if Components[I] is TControl then
        begin
          C := TControl(Components[I]);
          L.Add(Format('%s %s  L%d T%d W%d H%d',
            [C.ClassName, C.Name, C.Left, C.Top, C.Width, C.Height]));
        end;
    Result := L.Text;
  finally
    L.Free;
  end;
end;

end.
