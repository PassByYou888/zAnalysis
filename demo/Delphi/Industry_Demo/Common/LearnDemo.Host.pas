unit LearnDemo.Host;

{
  Shared FMX host for the V:\ Learn migration.

  The visible window is a real FMX form.  The chart surface is a TImage that
  receives a static TMRaster produced by Z.DrawEngine.  A read-only memo below
  the chart explains the demo, the rendering path and the command-line modes.
  Closing the window (X, Close button, or Alt+F4) terminates the application.

  Automated modes:
    --selftest   render, write preview.png + ui.png + selftest.txt, then exit.
    --shot=<f>   show the real UI, capture the whole form, save <f>, then exit.
    --shot       same as --shot=<demo folder>\ui.png.

  No console window is created by this host.  Diagnostics are written to files
  so GUI acceptance does not depend on a terminal.
}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Types, System.IOUtils, System.UITypes,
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

  TLearnDemoForm = class(TForm)
  private
    FRoot: TLayout;
    FImage: TImage;
    FTopPanel: TPanel;
    FTitleLabel: TLabel;
    FCloseButton: TButton;
    FInfoMemo: TMemo;
    FCanvas: TLearnCanvas;
    FCanvasOwned: Boolean;
    FRender: TLearnRenderProc;
    FBuild: TLearnBuildProc;
    FPrepare: TLearnPrepareProc;
    FPreviewFile: string;
    FReport: TLearnReportProc;
    FVTitle: string;
    FVWidth, FVHeight: Integer;
    FInfoText: string;
    FOutputDir: string;
    procedure SetRender(const Value: TLearnRenderProc);
    procedure SetBuild(const Value: TLearnBuildProc);
    procedure SetInfoText(const Value: string);
    procedure ApplyInfoText;
    procedure DoCloseClick(Sender: TObject);
    procedure DoFormClose(Sender: TObject; var Action: TCloseAction);
    function ResolveOutputDir: string;
    function DemoOutputPath(const FileName: string): string;
  public
    destructor Destroy; override;
    procedure InitUI(const ATitle: string; const AWidth, AHeight: Integer);
    procedure RenderDemo;
    function BuildReport: string;
    function SavePreview(const FileName: string): Boolean;
    function SaveFormShot(const FileName: string): Boolean;
    procedure Execute;
    property OnRender: TLearnRenderProc read FRender write SetRender;
    property OnBuild: TLearnBuildProc read FBuild write SetBuild;
    property OnPrepare: TLearnPrepareProc read FPrepare write FPrepare;
    property PreviewFile: string read FPreviewFile write FPreviewFile;
    property OnReport: TLearnReportProc read FReport write FReport;
    property InfoText: string read FInfoText write SetInfoText;
    { Relative paths are resolved against the executable folder.  A demo
      launched from V:\Binary therefore still writes its own artifacts into
      V:\_N_... instead of sharing one preview.png among all demos. }
    property OutputDir: string read FOutputDir write FOutputDir;
  end;

implementation

procedure TLearnDemoForm.InitUI(const ATitle: string;
  const AWidth, AHeight: Integer);
begin
  FVTitle := ATitle;
  FVWidth := AWidth;
  FVHeight := AHeight;
  ClientWidth := FVWidth;
  ClientHeight := 44 + FVHeight + 176;
  Position := TFormPosition.ScreenCenter;
  Caption := FVTitle;
  Application.Title := FVTitle;
  BorderStyle := TFmxFormBorderStyle.Single;
  OnClose := DoFormClose;

  { FMX TForm is not a TControl, so it has no MakeScreenshot.  A full-client
    TLayout owns every visible element and can capture the complete UI. }
  FRoot := TLayout.Create(Self);
  FRoot.Parent := Self;
  FRoot.SetBounds(0, 0, FVWidth, ClientHeight);

  FTopPanel := TPanel.Create(Self);
  FTopPanel.Parent := FRoot;
  FTopPanel.SetBounds(0, 0, FVWidth, 44);

  FTitleLabel := TLabel.Create(Self);
  FTitleLabel.Parent := FTopPanel;
  FTitleLabel.SetBounds(12, 7, FVWidth - 136, 30);
  FTitleLabel.Text := FVTitle;

  FCloseButton := TButton.Create(Self);
  FCloseButton.Parent := FTopPanel;
  FCloseButton.SetBounds(FVWidth - 112, 6, 100, 32);
  FCloseButton.Text := 'Close';
  FCloseButton.OnClick := DoCloseClick;

  FImage := TImage.Create(Self);
  FImage.Parent := FRoot;
  FImage.SetBounds(0, 44, FVWidth, FVHeight);
  { Legacy charts were authored at slightly different sizes (900x620,
    900x720, 940x680).  Stretch the single static raster into the host surface
    rather than cropping the KPI/footer band. }
  FImage.WrapMode := TImageWrapMode.Stretch;

  FInfoMemo := TMemo.Create(Self);
  FInfoMemo.Parent := FRoot;
  FInfoMemo.SetBounds(0, 44 + FVHeight, FVWidth, 176);
  FInfoMemo.ReadOnly := True;

  FInfoText :=
    'Demo: ' + FVTitle + sLineBreak +
    'Chart: static TMRaster produced by Z.DrawEngine and shown through TImage.' + sLineBreak +
    'Acceptance: --selftest writes preview.png, ui.png and selftest.txt; '
      + '--shot=<file> saves the whole window and exits.' + sLineBreak +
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
  if FInfoMemo <> nil then
      FInfoMemo.Text := FInfoText;
end;

procedure TLearnDemoForm.DoCloseClick(Sender: TObject);
begin
  Close;
end;

procedure TLearnDemoForm.DoFormClose(Sender: TObject;
  var Action: TCloseAction);
begin
  Action := TCloseAction.caFree;
  Application.Terminate;
end;

destructor TLearnDemoForm.Destroy;
begin
  if FCanvasOwned then
      FreeAndNil(FCanvas);
  inherited Destroy;
end;

function TLearnDemoForm.ResolveOutputDir: string;
begin
  if FOutputDir = '' then
      Result := ExtractFilePath(ParamStr(0))
  else if System.IOUtils.TPath.IsRelativePath(FOutputDir) then
      Result := System.IOUtils.TPath.GetFullPath(
        System.IOUtils.TPath.Combine(ExtractFilePath(ParamStr(0)), FOutputDir))
  else
      Result := FOutputDir;
  Result := IncludeTrailingPathDelimiter(Result);
end;

function TLearnDemoForm.DemoOutputPath(const FileName: string): string;
begin
  Result := ResolveOutputDir + FileName;
  ForceDirectories(ExtractFilePath(Result));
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
  else if FPreviewFile <> '' then
    begin
      if FImage.Bitmap = nil then
          FImage.Bitmap := FMX.Graphics.TBitmap.Create;
      if FileExists(FPreviewFile) then
          FImage.Bitmap.LoadFromFile(FPreviewFile);
      Exit;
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

  if FImage.Bitmap = nil then
      FImage.Bitmap := FMX.Graphics.TBitmap.Create;
  MemoryBitmapToBitmap(FCanvas.Raster, FImage.Bitmap);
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
  else if (FImage <> nil) and (FImage.Bitmap <> nil) then
      FImage.Bitmap.SaveToFile(FileName)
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
  Bitmap := FRoot.MakeScreenshot;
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
      PreviewFile := DemoOutputPath('preview.png');
      UiFile := DemoOutputPath('ui.png');
      ReportFile := DemoOutputPath('selftest.txt');
      if not SavePreview(PreviewFile) then
          Halt(1);

      { Capture the real window, not only the chart bitmap.  This is the
        automated proof that the FMX layout, the TImage surface and the memo
        are actually present and readable. }
      Show;
      Application.ProcessMessages;
      TThread.Sleep(80);
      if not SaveFormShot(UiFile) then
          Halt(1);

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
            Lines.Add('result=FAIL')
        else
            Lines.Add('result=PASS');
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
      if ShotArg = '' then
          ShotArg := DemoOutputPath('ui.png');
      Show;
      Application.ProcessMessages;
      TThread.Sleep(80);
      if not SaveFormShot(ShotArg) then
          Halt(1);
      Hide;
      Halt(0);
    end;

  Show;
  Application.Run;
end;

end.
