unit LearnDemo.Surface;

{

  Single page surface for the V:\ industry demos (_297.._345).

  Rewritten so that the window is a real .fmx form, not a form whose children
  are built in code.  The form unit declares the controls and the .fmx owns
  every coordinate, size and anchor; this class only binds to those controls by
  name, paints the chart into the TImage and keeps the automation contract:

    --selftest     render, write preview.png + ui.png + selftest.txt, exit 0/1
    --shot=<file>  show the real window, capture the whole form, exit
    --size=WxH     render at a different client size, to prove re-layout

  Measured constraints kept:

    * Application.CreateForm + .fmx faults inside FMX on this toolchain, while
      TForm.Create(nil) streams the same resource fine; the .dpr therefore
      creates the form with Create.
    * The chart is re-rendered at the visible size instead of being stretched,
      and a 60 ms timer debounces the resize storm a window drag produces.
    * A missing control raises a named error: silently rendering into a nil
      TImage was how an earlier pass lost a whole page.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Types, System.Math, System.IOUtils, System.UITypes,
  FMX.Types, FMX.Forms, FMX.Controls, FMX.Objects, FMX.Graphics,
  FMX.Memo, FMX.StdCtrls, FMX.Layouts,
  Z.Core, Z.MemoryRaster, Z.DrawEngine, Z.DrawEngine.SlowFMX,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  TSurfaceRenderProc = reference to procedure(const Canvas: TLearnCanvas;
    const Width, Height: Integer);
  TSurfaceReportProc = reference to function: string;

  TLearnSurface = class
  private
    FForm: TForm;
    FRoot: TLayout;
    FImage: TImage;
    FTitleLabel: TLabel;
    FCloseButton: TButton;
    FInfoMemo: TMemo;
    FCanvas: TLearnCanvas;
    FRender: TSurfaceRenderProc;
    FReport: TSurfaceReportProc;
    FTitle: string;
    FWidth, FHeight: Integer;
    FInfoText: string;
    FOutputDir: string;
    FResizeTimer: TTimer;
    FRendering: Boolean;
    procedure BindControls;
    procedure ApplyInfoText;
    procedure SetInfoText(const Value: string);
    procedure DoCloseClick(Sender: TObject);
    procedure DoFormClose(Sender: TObject; var Action: TCloseAction);
    procedure DoFormResize(Sender: TObject);
    procedure DoResizeTimer(Sender: TObject);
    function ImageWidth: Integer;
    function ImageHeight: Integer;
    function ResolveOutputDir: string;
    function DemoOutputPath(const FileName: string): string;
  public
    constructor Create(const AForm: TForm; const ATitle: string;
      const AWidth, AHeight: Integer);
    destructor Destroy; override;
    procedure RenderDemo;
    function BuildReport: string;
    function SavePreview(const FileName: string): Boolean;
    function SaveFormShot(const FileName: string): Boolean;
    procedure Execute;
    property OnRender: TSurfaceRenderProc read FRender write FRender;
    property OnReport: TSurfaceReportProc read FReport write FReport;
    property InfoText: string read FInfoText write SetInfoText;
    { Relative paths resolve against the executable folder, so a demo launched
      from V:\Binary writes under data\<demo>. }
    property OutputDir: string read FOutputDir write FOutputDir;
  end;

implementation

constructor TLearnSurface.Create(const AForm: TForm; const ATitle: string;
  const AWidth, AHeight: Integer);
begin
  inherited Create;
  FForm := AForm;
  FTitle := ATitle;
  FWidth := AWidth;
  FHeight := AHeight;

  BindControls;

  FForm.Caption := FTitle;
  Application.Title := FTitle;
  FForm.OnClose := DoFormClose;
  FCloseButton.OnClick := DoCloseClick;
  FTitleLabel.Text := FTitle;

  FResizeTimer := TTimer.Create(FForm);
  FResizeTimer.Interval := 60;
  FResizeTimer.Enabled := False;
  FResizeTimer.OnTimer := DoResizeTimer;
  FForm.OnResize := DoFormResize;
end;

destructor TLearnSurface.Destroy;
begin
  if FResizeTimer <> nil then
      FResizeTimer.Enabled := False;
  FCanvas.Free;
  inherited Destroy;
end;

procedure TLearnSurface.BindControls;
var
  Missing: string;
  function Need(const AName: string; const AClass: TClass): TControl;
  var
    C: TComponent;
  begin
    Result := nil;
    C := FForm.FindComponent(AName);
    if (C = nil) or (not (C is AClass)) then
        Missing := Missing + AName + ' '
    else
        Result := TControl(C);
  end;
begin
  Missing := '';
  FRoot := TLayout(Need('LayoutRoot', TLayout));
  FTitleLabel := TLabel(Need('LblTitle', TLabel));
  FCloseButton := TButton(Need('BtnClose', TButton));
  FImage := TImage(Need('ImgChart', TImage));
  FInfoMemo := TMemo(Need('MemoInfo', TMemo));
  if Missing <> '' then
      raise Exception.CreateFmt('%s: .fmx is missing %s', [FForm.ClassName, Missing]);
end;

procedure TLearnSurface.DoCloseClick(Sender: TObject);
begin
  { the close button is ours, not the window's: Close queues the close and
    Terminate ends the message loop, so no process outlives the window }
  FForm.Close;
  Application.Terminate;
end;

procedure TLearnSurface.DoFormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action := TCloseAction.caFree;
  Application.Terminate;
end;

function TLearnSurface.ImageWidth: Integer;
begin
  if (FImage <> nil) and (FImage.Width >= 64) then
      Result := Round(FImage.Width)
  else
      Result := FWidth;
end;

function TLearnSurface.ImageHeight: Integer;
begin
  if (FImage <> nil) and (FImage.Height >= 64) then
      Result := Round(FImage.Height)
  else
      Result := FHeight;
end;

procedure TLearnSurface.DoFormResize(Sender: TObject);
begin
  if FResizeTimer = nil then
      Exit;
  { restart the countdown on every step so only the final size is rendered }
  FResizeTimer.Enabled := False;
  FResizeTimer.Enabled := True;
end;

procedure TLearnSurface.DoResizeTimer(Sender: TObject);
begin
  FResizeTimer.Enabled := False;
  RenderDemo;
end;

procedure TLearnSurface.ApplyInfoText;
begin
  if FInfoMemo <> nil then
      FInfoMemo.Text := FInfoText;
end;

procedure TLearnSurface.SetInfoText(const Value: string);
begin
  FInfoText := Value;
  ApplyInfoText;
end;

function TLearnSurface.ResolveOutputDir: string;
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

function TLearnSurface.DemoOutputPath(const FileName: string): string;
begin
  Result := ResolveOutputDir + FileName;
  ForceDirectories(ExtractFilePath(Result));
end;

procedure TLearnSurface.RenderDemo;
var
  W, H: Integer;
begin
  if FRendering then
      Exit;
  if FCanvas = nil then
    begin
      FCanvas := NewLearnCanvas;
      { Chinese text and window driven scaling are enabled only here: the
        surface serves the 297..345 series, the older Learn demos keep the
        ASCII bitmap font and their fixed layout. }
      FCanvas.NativeText := True;
      FCanvas.FontFace := 'Microsoft YaHei UI';
      FCanvas.DesignWidth := FWidth;
      FCanvas.DesignHeight := FHeight;
    end;
  FRendering := True;
  try
    W := Max(160, ImageWidth);
    H := Max(120, ImageHeight);
    { the raster matches the visible area, while the scene keeps working in the
      1440x690 design space; the canvas maps between the two }
    FCanvas.SetSize(W, H, VDemoBg);
    if Assigned(FRender) then
        FRender(FCanvas, FWidth, FHeight);
    { a chart built through the compatibility facade queues DrawEngine commands;
      one Flush turns them into pixels }
    FCanvas.Flush;
    if FImage.Bitmap = nil then
        FImage.Bitmap := FMX.Graphics.TBitmap.Create;
    MemoryBitmapToBitmap(FCanvas.Raster, FImage.Bitmap);
  finally
    FRendering := False;
  end;
end;

function TLearnSurface.BuildReport: string;
begin
  if Assigned(FReport) then
      Result := FReport()
  else
      Result := 'TOTAL_FAIL=0';
end;

function TLearnSurface.SavePreview(const FileName: string): Boolean;
begin
  Result := False;
  if ExtractFilePath(FileName) <> '' then
      ForceDirectories(ExtractFilePath(FileName));
  if FCanvas = nil then
      Exit;
  FCanvas.Flush;
  FCanvas.SaveToFile(FileName);
  Result := FileExists(FileName);
end;

function TLearnSurface.SaveFormShot(const FileName: string): Boolean;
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
begin
  Result := '';
  for I := 1 to ParamCount do
    if (Pos(Key, ParamStr(I)) = 1) and (Length(ParamStr(I)) > Length(Key)) then
        Exit(Copy(ParamStr(I), Length(Key) + 1, MaxInt));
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

procedure TLearnSurface.Execute;
var
  PreviewFile, UiFile, ReportFile, ReportText, ShotArg, LineText, SizeArg: string;
  Lines: TStringList;
  FailCount, I, P: Integer;
  SizeW, SizeH: Integer;
begin
  { --size=WxH lets the automated modes prove that the chart re-lays itself out
    for another window size instead of being stretched. }
  SizeArg := ArgValue('--size=');
  if SizeArg <> '' then
    begin
      P := Pos('x', LowerCase(SizeArg));
      if P > 0 then
        begin
          SizeW := StrToIntDef(Copy(SizeArg, 1, P - 1), 0);
          SizeH := StrToIntDef(Copy(SizeArg, P + 1, MaxInt), 0);
          if (SizeW >= 640) and (SizeH >= 360) then
            begin
              FForm.ClientWidth := SizeW;
              FForm.ClientHeight := 44 + SizeH + 176;
              Application.ProcessMessages;
            end;
        end;
    end;

  RenderDemo;

  if HasArg('--selftest') then
    begin
      PreviewFile := DemoOutputPath('preview.png');
      UiFile := DemoOutputPath('ui.png');
      ReportFile := DemoOutputPath('selftest.txt');
      if not SavePreview(PreviewFile) then
          Halt(1);

      FForm.Show;
      Application.ProcessMessages;
      TThread.Sleep(120);
      Application.ProcessMessages;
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
        { a demo that forgets to emit TOTAL_FAIL must fail, otherwise an empty
          report would silently pass automated acceptance }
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
      FForm.Show;
      Application.ProcessMessages;
      TThread.Sleep(120);
      Application.ProcessMessages;
      if not SaveFormShot(ShotArg) then
          Halt(1);
      FForm.Hide;
      Halt(0);
    end;

  FForm.Show;
  Application.Run;
end;

end.
