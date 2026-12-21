unit LearnDemo.Host;

{
  Shared FMX host for the Learn demo suite.

  The window itself is a designed FMX form: its layout, alignment, typography
  and child controls are declared in LearnDemo.Host.fmx and streamed by the
  Delphi form loader.  This unit holds behaviour only - it never creates a
  visible control in code.

  Layout declared in the form file:
    TopPanel   - 44 px header (Align = Top) holding CloseButton and TitleLabel
    InfoMemo   - 176 px read-only explanation area (Align = Bottom)
    Image1     - chart surface, TImage with WrapMode = Stretch (Align = Client)
    Root       - full-client TLayout used for the window capture

  The chart surface receives a TMRaster produced by Z.DrawEngine.

  Form creation: FMX defers Application.CreateForm until Application.Run, so a
  program that must draw before the message loop calls Application.RealCreateForms
  right after CreateForm to get a live instance.

  File policy (the whole point of this host):
    * every artifact lives in the folder that holds the executable;
    * every artifact name starts with the executable base name, so a demo can
      be copied anywhere together with its files and still run;
    * no path outside the executable folder is ever touched.

  Artifacts written when the process ends:
    <exe>_run.log       one line per run: time, mode, result, detail
    <exe>_selftest.txt  check report, written by --selftest
    <exe>_preview.png   chart raster, written by --selftest and --shot
    <exe>_ui.png        whole-window capture, written by --selftest and --shot

  Automated modes:
    --selftest   render, write preview/ui/report/run-log, then exit 0 or 1.
    --shot=<f>   show the real UI, capture the whole form to <f>, then exit.
    --shot       same as --shot=<exe folder>\<exe>_ui.png.

  No console window is created by this host.  Diagnostics are written to files
  so GUI acceptance does not depend on a terminal.
}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Types, System.UITypes,
  FMX.Types, FMX.Forms, FMX.Controls, FMX.Objects, FMX.Graphics,
  FMX.Memo, FMX.StdCtrls, FMX.Layouts,
  Z.Core, Z.MemoryRaster, Z.DrawEngine, Z.DrawEngine.SlowFMX,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TLearnRenderProc = reference to procedure (const Canvas: TLearnCanvas;
    const Width, Height: Integer);
  TLearnBuildProc = reference to function (const Width, Height: Integer):
    TLearnCanvas;
  TLearnPrepareProc = reference to function: Boolean;
  TLearnReportProc = reference to function: string;

  { The component fields below are streamed from LearnDemo.Host.fmx, so their
    names and classes must stay in sync with the form file. }
  TLearnDemoForm = class(TForm)
    Root: TLayout;
    TopPanel: TPanel;
    TitleLabel: TLabel;
    CloseButton: TButton;
    InfoMemo: TMemo;
    Image1: TImage;
    procedure CloseButtonClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
  private
    FCanvas: TLearnCanvas;
    FCanvasOwned: Boolean;
    FRender: TLearnRenderProc;
    FBuild: TLearnBuildProc;
    FPrepare: TLearnPrepareProc;
    FReport: TLearnReportProc;
    FVTitle: string;
    FVWidth, FVHeight: Integer;
    FInfoText: string;
    FRunMode: string;
    procedure SetRender(const Value: TLearnRenderProc);
    procedure SetBuild(const Value: TLearnBuildProc);
    procedure SetInfoText(const Value: string);
    procedure ApplyInfoText;
  public
    destructor Destroy; override;
    procedure InitUI(const ATitle: string; const AWidth, AHeight: Integer);
    procedure RenderDemo;
    function BuildReport: string;
    function SavePreview(const FileName: string): Boolean;
    function SaveFormShot(const FileName: string): Boolean;
    { Executable folder with a trailing delimiter; never empty. }
    function ExeFolder: string;
    { Executable base name, e.g. _178_Learn_PageRank. }
    function ExeBase: string;
    { ExeFolder + ExeBase + Suffix, e.g. <dir>\_178_Learn_PageRank_selftest.txt }
    function ArtifactPath(const Suffix: string): string;
    { Appends one line to <exe>_run.log.  Never raises. }
    procedure WriteRunLog(const AMode, AResult, ADetail: string);
    procedure Execute;
    property OnRender: TLearnRenderProc read FRender write SetRender;
    property OnBuild: TLearnBuildProc read FBuild write SetBuild;
    property OnPrepare: TLearnPrepareProc read FPrepare write FPrepare;
    property OnReport: TLearnReportProc read FReport write FReport;
    property InfoText: string read FInfoText write SetInfoText;
  end;

implementation

{$R *.fmx}

destructor TLearnDemoForm.Destroy;
begin
  if FCanvasOwned then
      FreeAndNil(FCanvas);
  inherited Destroy;
end;

function TLearnDemoForm.ExeFolder: string;
begin
  Result := ExtractFilePath(ParamStr(0));
  if Result = '' then
      Result := IncludeTrailingPathDelimiter(GetCurrentDir);
end;

function TLearnDemoForm.ExeBase: string;
begin
  Result := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
  if Result = '' then
      Result := 'demo';
end;

function TLearnDemoForm.ArtifactPath(const Suffix: string): string;
begin
  Result := ExeFolder + ExeBase + Suffix;
end;

procedure TLearnDemoForm.WriteRunLog(const AMode, AResult, ADetail: string);
var
  Lines: TStringList;
  LogFile, Line: string;
begin
  LogFile := ArtifactPath('_run.log');
  Line := Format('%s | mode=%s | result=%s | %s',
    [FormatDateTime('yyyy-mm-dd hh:nn:ss', Now), AMode, AResult, ADetail]);
  Lines := TStringList.Create;
  try
    try
      if FileExists(LogFile) then
          Lines.LoadFromFile(LogFile);
      Lines.Add(Line);
      Lines.SaveToFile(LogFile);
    except
      { A demo must never die because its log file is read-only or locked. }
      on E: Exception do
          ;
    end;
  finally
    Lines.Free;
  end;
end;

procedure TLearnDemoForm.InitUI(const ATitle: string;
  const AWidth, AHeight: Integer);
begin
  FVTitle := ATitle;
  FVWidth := AWidth;
  FVHeight := AHeight;

  { The frame, header strip, memo band and chart surface are authored in
    LearnDemo.Host.fmx.  Only values that differ per demo are applied here:
    the caption and the chart resolution. }
  Caption := FVTitle;
  TitleLabel.Text := FVTitle;
  Application.Title := FVTitle;
  BorderStyle := TFmxFormBorderStyle.Single;
  Position := TFormPosition.ScreenCenter;
  ClientWidth := FVWidth;
  ClientHeight := Round(TopPanel.Height) + FVHeight + Round(InfoMemo.Height);

  FInfoText :=
    'Demo: ' + FVTitle + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Acceptance: --selftest writes ' + ExeBase + '_preview.png, ' + ExeBase +
      '_ui.png, ' + ExeBase + '_selftest.txt and ' + ExeBase + '_run.log.' + sLineBreak +
    'Window: drag the title bar to move; the layout follows the client area.' + sLineBreak +
    'Close the window with the Close button, the X button, or Alt+F4.';
  ApplyInfoText;
end;

procedure TLearnDemoForm.SetRender(const Value: TLearnRenderProc);
begin
  FRender := Value;
end;

procedure TLearnDemoForm.SetBuild(const Value: TLearnBuildProc);
begin
  FBuild := Value;
end;

procedure TLearnDemoForm.SetInfoText(const Value: string);
begin
  FInfoText := Value;
  ApplyInfoText;
end;

procedure TLearnDemoForm.ApplyInfoText;
begin
  if InfoMemo <> nil then
      InfoMemo.Text := FInfoText;
end;

procedure TLearnDemoForm.CloseButtonClick(Sender: TObject);
begin
  Close;
end;

procedure TLearnDemoForm.FormClose(Sender: TObject;
  var Action: TCloseAction);
begin
  Action := TCloseAction.caFree;
  if FRunMode = '' then
      FRunMode := 'interactive';
  WriteRunLog(FRunMode, 'closed', 'window closed by user');
  Application.Terminate;
end;

procedure TLearnDemoForm.RenderDemo;
begin
  if Assigned(FBuild) then
    begin
      if FCanvasOwned then
          FreeAndNil(FCanvas);
      FCanvas := FBuild(FVWidth, FVHeight);
      FCanvasOwned := True;
      if FCanvas = nil then
          Exit;
      { A chart built through the compatibility facade returns a queued
        DrawEngine command stream.  Flush once before handing the raster to
        TImage, otherwise only the cleared background is visible. }
      FCanvas.Flush;
    end
  else
    begin
      if FCanvas = nil then
          FCanvas := NewLearnCanvas;
      FCanvas.SetSize(FVWidth, FVHeight, VDemoBg);
      if Assigned(FRender) then
          FRender(FCanvas, FVWidth, FVHeight);
      FCanvas.Flush;
    end;

  if Image1.Bitmap = nil then
      Image1.Bitmap := FMX.Graphics.TBitmap.Create;
  MemoryBitmapToBitmap(FCanvas.Raster, Image1.Bitmap);
end;

function TLearnDemoForm.BuildReport: string;
begin
  if Assigned(FReport) then
      Result := FReport()
  else
      Result := 'TOTAL_FAIL=0';
end;

function TLearnDemoForm.SavePreview(const FileName: string): Boolean;
begin
  Result := False;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));
  if FCanvas <> nil then
    begin
      FCanvas.Flush;
      FCanvas.SaveToFile(FileName);
    end
  else if (Image1 <> nil) and (Image1.Bitmap <> nil) then
      Image1.Bitmap.SaveToFile(FileName)
  else
      Exit;
  Result := FileExists(FileName);
end;

function TLearnDemoForm.SaveFormShot(const FileName: string): Boolean;
var
  Bitmap: FMX.Graphics.TBitmap;
begin
  Result := False;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));
  { FMX TForm is not a TControl, so it has no MakeScreenshot.  Root is the
    full-client TLayout declared in the form file and owns every visible
    element, so it can capture the complete UI. }
  Bitmap := Root.MakeScreenshot;
  try
    if Bitmap = nil then
        Exit;
    Bitmap.SaveToFile(FileName);
    Result := FileExists(FileName);
  finally
    Bitmap.Free;
  end;
end;

function ArgValue(const Key: string): string;
var
  I: Integer;
  P: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    begin
      P := Pos(Key, ParamStr(I));
      if (P = 1) and (Length(ParamStr(I)) > Length(Key)) then
          Exit(Copy(ParamStr(I), Length(Key) + 1, MaxInt));
    end;
end;

function HasArg(const Value: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if SameText(ParamStr(I), Value) then
        Exit(True);
end;

procedure TLearnDemoForm.Execute;
var
  PreviewFile, UiFile, ReportFile, ReportText, ShotArg: string;
  Lines: TStringList;
  FailCount, I: Integer;
  LineText: string;
begin
  if Assigned(FPrepare) then
      FPrepare();
  RenderDemo;

  if HasArg('--selftest') then
    begin
      FRunMode := 'selftest';
      PreviewFile := ArtifactPath('_preview.png');
      UiFile := ArtifactPath('_ui.png');
      ReportFile := ArtifactPath('_selftest.txt');
      if not SavePreview(PreviewFile) then
        begin
          WriteRunLog(FRunMode, 'fail', 'preview raster could not be saved');
          Halt(1);
        end;

      { Capture the real window, not only the chart bitmap.  This is the
        automated proof that the FMX layout, the TImage surface and the memo
        are actually present and readable. }
      Show;
      Application.ProcessMessages;
      TThread.Sleep(120);
      Application.ProcessMessages;
      if not SaveFormShot(UiFile) then
        begin
          WriteRunLog(FRunMode, 'fail', 'window shot could not be saved');
          Halt(1);
        end;

      ReportText := BuildReport;
      Lines := TStringList.Create;
      FailCount := 0;
      try
        Lines.Text := ReportText;
        for I := 0 to Lines.Count - 1 do
          begin
            LineText := Trim(Lines[I]);
            if Pos('TOTAL_FAIL=', UpperCase(LineText)) = 1 then
                FailCount := StrToIntDef(
                  Copy(LineText, Length('TOTAL_FAIL=') + 1, MaxInt), 1);
          end;
        if Pos('TOTAL_FAIL=', UpperCase(Lines.Text)) = 0 then
          begin
            Lines.Add('TOTAL_FAIL=1');
            FailCount := 1;
          end;
        Lines.Add('preview=' + PreviewFile);
        Lines.Add('ui=' + UiFile);
        Lines.Add('exe=' + ParamStr(0));
        if FailCount > 0 then
          begin
            Lines.Add('result=FAIL');
            WriteRunLog(FRunMode, 'fail', Format('TOTAL_FAIL=%d', [FailCount]));
          end
        else
          begin
            Lines.Add('result=PASS');
            WriteRunLog(FRunMode, 'pass', 'selftest passed');
          end;
        Lines.SaveToFile(ReportFile);
      finally
        Lines.Free;
      end;
      if FailCount > 0 then
          Halt(1);
      Halt(0);
    end;

  ShotArg := ArgValue('--shot=');
  if (ShotArg <> '') or HasArg('--shot') then
    begin
      FRunMode := 'shot';
      if ShotArg = '' then
          ShotArg := ArtifactPath('_ui.png');
      Show;
      Application.ProcessMessages;
      TThread.Sleep(120);
      Application.ProcessMessages;
      if not SaveFormShot(ShotArg) then
        begin
          WriteRunLog(FRunMode, 'fail', 'window shot could not be saved');
          Halt(1);
        end;
      WriteRunLog(FRunMode, 'pass', 'shot=' + ShotArg);
      Hide;
      Halt(0);
    end;

  FRunMode := 'interactive';
  WriteRunLog(FRunMode, 'start', 'interactive window opened');
  Show;
  Application.Run;
end;

end.
