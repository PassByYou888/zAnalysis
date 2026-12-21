unit MotionDemo.Host;

{
  UNATTENDED HOST FOR THE MOTION DEMO SERIES (277 .. 279)
  ======================================================

  WHAT THIS UNIT OWNS
  -------------------
  The FMX form of a demo supplies two things and nothing else: a TPaintBox to
  paint on and a TTimer to drive the animation clock.  Everything else -
  command line parsing, the live paint path, the unattended capture path, the
  run log, the parameter data file - is here, so the three demos cannot drift
  apart.

  TWO PLANES, ONE SCENE
  ---------------------
    live paint   the draw engine is bound to the paint box canvas.  The page
                 re-lays out for whatever size the window has, because every
                 rectangle is derived from the context size, never from a
                 constant.
    automation   the draw engine is bound to an off screen 1600 x 900 TBitmap.
                 Frames are captured with fixed times (0.90 s apart), so a
                 capture is reproducible and does not depend on the window
                 being visible, focused or even created.

  WHY THE AUTOMATION PATH DOES NOT USE PaintTo
  -------------------------------------------
  PaintTo needs a realised window and silently produces a blank bitmap when
  the form was never shown.  Rendering into our own bitmap uses exactly the
  same scene code and the same engine, so the PNG is identical without that
  environmental dependency.

  FILE CONTRACT
  -------------
  Every file is written into the directory of the exe and carries the exe name
  as its prefix, so the exe plus its files can be copied anywhere:

    <exe>_data.json     live parameters, read back on the next start
    <exe>_run.log       trace and status of the last run, started empty
    <exe>_screen.png    the live page at exit (or of a --ui-shot run)
    <exe>_frame_NN.png  one frame per capture step of an --auto run

  No absolute path is built and no sub directory is created.

  PASS / FAIL CONTRACT
  --------------------
  An automated run is successful when
    * the process exits with code 0,
    * <exe>_run.log contains "auto_complete frames=N exit=0" and its last line
      is "host:auto-done exit=0",
    * <exe>_frame_00 .. frame_N-1.png exist and are non trivial,
    * the scene's Report() lines carry the numbers the demo claims.
  A missing frame or an exception downgrades the exit code to 1 and the reason
  is written into the run log; nothing is silently swallowed.
}

interface

uses
  System.SysUtils,
  System.Classes,
  System.Types,
  System.UITypes,
  System.Math,
  System.IOUtils,
  System.Diagnostics,
  FMX.Forms,
  FMX.Types,
  FMX.Graphics,
  FMX.StdCtrls,
  FMX.Objects,
  FMX.Controls,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.Json,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  MotionDemo.Chrome;

type
  { Handles of the runtime parameter deck.  The layout itself is described in
    the .fmx file, so the deck is a designed form, not a panel painted from
    code; the host only binds behaviour to the controls it is handed.  Any
    member may be nil, and a parameter row the scene does not declare is hidden
    instead of being left on screen doing nothing. }
  TMotionDeck = record
    ParamBar: array [0 .. 2] of TTrackBar;
    ParamValue: array [0 .. 2] of TLabel;
    ParamName: array [0 .. 2] of TLabel;
    SpeedBar: TTrackBar;
    SpeedValue: TLabel;
    AnimateCheck: TCheckBox;
    StatusLabel: TLabel;
    ResetButton: TButton;
    SnapshotButton: TButton;
    ExitButton: TButton;
  end;

  TMotionDemoHost = class
  private
    FForm: TForm;
    FSurface: TPaintBox;
    FScene: TDemoScene;
    FDeck: TMotionDeck;
    FShotIndex: Integer;
    FDeckClock: TStopwatch;      { record type: armed flag kept separately }
    FDeckClockLive: Boolean;
    FDeckTicks: Integer;
    FDeckMark: Int64;
    FDeckTest: Boolean;
    FLiveIntf: TDrawEngineInterface_FMX;
    FLiveEng: TDrawEngine;
    FExitCode: Integer;
    FAutoMode: Boolean;
    FAutoFrames: Integer;
    FUiShot: string;
    FTime: Double;
    FSpeed: Single;
    FAnimate: Boolean;
    FParam: array [0 .. 2] of Single;
    FFrameIndex: Integer;
    { Guards the one-shot exit paperwork. }
    FExitFilesDone: Boolean;

    procedure Trace(const AText: string);
    procedure LogStatus(const AText: string);
    { Pulls the measured values out of the scene and writes them to the run log.
      A screenshot without numbers cannot be verified, so every exit path that
      produced a picture calls this. }
    procedure LogReport;
    { <exe dir>\<exe base><ASuffix>, the only place this host ever writes. }
    function DemoFile(const ASuffix: string): string;
    procedure LoadDemoData;
    procedure SaveDemoData;
    procedure FlushLog;
    procedure FormCloseHandler(Sender: TObject; var Action: TCloseAction);
    procedure FillContext(out Ctx: TDemoContext; const AWidth, AHeight: Integer;
      const ATime: Double; const AIndex, ACount: Integer; const ALive: Boolean);
    function RenderInto(AEngine: TDrawEngine): Boolean;
    { Rewrites the value captions from the current parameter values. }
    procedure DeckRefresh;
    { Captures the live window (deck included) into AFileName. }
    function CaptureWindow(const AFileName: string): Boolean;
  public
    constructor Create(AForm: TForm; ASurface: TPaintBox; AScene: TDemoScene);
    destructor Destroy; override;
    { Reads --auto / --frames / --ui-shot / --p0..--p2 / --speed.
      Live parameter defaults must already be set by the scene. }
    procedure ParseCommandLine;
    function UsesAutomation: Boolean;
    { Runs the whole unattended session.  Returns False when nothing was asked
      for; raises nothing, every failure lands in the run log. }
    function RunAutomation: Boolean;
    { Writes data json, the run log and the window shot exactly once. }
    procedure WriteExitArtifacts;
    { Paints the live page into the paint box canvas. }
    procedure PaintLive;
    { Advances the animation clock by one timer tick. }
    procedure Advance;
    { Binds the designed deck to the scene.  Call once, after the form exists. }
    procedure AttachDeck(const ADeck: TMotionDeck);
    { Deck behaviour.  The .fmx wires its controls to the form's forwarders,
      which call straight into these, so a demo form carries no logic.  They are
      public because the forwarders live in the demo unit. }
    procedure DeckBarChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
    { True when the caller asked for the deck self test. }
    function DeckTestPending: Boolean;
    { Drives every deck verb through the same code paths the mouse uses and
      writes one decktest: line per check.  A human cannot click inside an
      unattended build, so this is how the deck stays verified. }
    procedure RunDeckTest;
    property ExitCode: Integer read FExitCode;
    property Scene: TDemoScene read FScene;
    property Animate: Boolean read FAnimate write FAnimate;
  end;

{ True when the caller asked for an unattended run.  FMX defers real form
  creation until the message loop starts, so the .dpr must not rely on
  OnCreate having fired. }
function HasAutomationArg: Boolean;

implementation

function HasAutomationArg: Boolean;
var
  I: Integer;
  S: string;
begin
  Result := False;
  for I := 1 to ParamCount do
    begin
      S := ParamStr(I);
      if SameText(S, '--auto') or S.StartsWith('--ui-shot') then
          Exit(True);
    end;
end;

constructor TMotionDemoHost.Create(AForm: TForm; ASurface: TPaintBox;
  AScene: TDemoScene);
var
  I: Integer;
begin
  inherited Create;
  FForm := AForm;
  FSurface := ASurface;
  FScene := AScene;
  FSpeed := 1.0;
  FAnimate := True;
  FExitCode := 0;
  FAutoFrames := 4;
  FTime := 0;
  FFrameIndex := 0;
  for I := 0 to 2 do
      if (AScene <> nil) and (I < AScene.LiveParamCount) then
          FParam[I] := AScene.LiveParams[I].Default;

  { One log per run: the exit log describes this run only.  The file is
    emptied at the start so a crash keeps whatever was written until then. }
  if TFile.Exists(DemoFile('_run.log')) then
      TFile.Delete(DemoFile('_run.log'));
  Trace('host:create');

  LoadDemoData;

  { OnClose is assigned in code so the .fmx stays a pure layout description. }
  if FForm <> nil then
      FForm.OnClose := FormCloseHandler;
end;

destructor TMotionDemoHost.Destroy;
begin
  WriteExitArtifacts;
  FLiveEng.Free;
  FLiveIntf.Free;
  inherited Destroy;
end;

function TMotionDemoHost.DemoFile(const ASuffix: string): string;
begin
  Result := ExtractFilePath(ParamStr(0)) +
    ChangeFileExt(ExtractFileName(ParamStr(0)), '') + ASuffix;
end;

procedure TMotionDemoHost.Trace(const AText: string);
begin
  { Immediate, append-only diagnostics: a run that dies still leaves a log. }
  TFile.AppendAllText(DemoFile('_run.log'),
    Format('%s %s'#13#10, [FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now), AText]));
end;

procedure TMotionDemoHost.LogStatus(const AText: string);
begin
  Trace('status: ' + AText);
end;

procedure TMotionDemoHost.LogReport;
var
  Lines: TStringList;
  I: Integer;
begin
  if FScene = nil then
      Exit;
  { The scene writes into a plain list and the host owns the file: the scene
    never learns a path, and the log keeps one format for every demo. }
  Lines := TStringList.Create;
  try
    FScene.Report(Lines);
    for I := 0 to Lines.Count - 1 do
        Trace('report: ' + Lines[I]);
  finally
    Lines.Free;
  end;
end;

{ Parameters are persisted as JSON so a restart continues where the last run
  stopped.  Loading clamps into the range the scene declares. }
procedure TMotionDemoHost.LoadDemoData;
var
  J: TZ_JsonObject;
  F: string;
  I: Integer;
begin
  F := DemoFile('_data.json');
  if not TFile.Exists(F) then
      Exit;
  J := TZ_JsonObject.Create;
  try
    J.LoadFromFile(F);
    if J.Exists('speed') then
        FSpeed := EnsureRange(J.GetFloat('speed'), 0.2, 2.0);
    if J.Exists('animate') then
        FAnimate := J.GetBool('animate');
    if FScene <> nil then
      for I := 0 to Min(2, FScene.LiveParamCount - 1) do
        if J.Exists('param' + IntToStr(I)) then
            FParam[I] := EnsureRange(J.GetFloat('param' + IntToStr(I)),
              FScene.LiveParams[I].Min, FScene.LiveParams[I].Max);
    Trace('data:loaded ' + ExtractFileName(F));
  finally
    J.Free;
  end;
end;

procedure TMotionDemoHost.SaveDemoData;
var
  J: TZ_JsonObject;
  I: Integer;
begin
  J := TZ_JsonObject.Create;
  try
    if FScene <> nil then
        J.SetString('scene', FScene.Meta.FileBase)
    else
        J.SetString('scene', '');
    for I := 0 to 2 do
        J.SetFloat('param' + IntToStr(I), FParam[I]);
    J.SetFloat('speed', FSpeed);
    J.SetBool('animate', FAnimate);
    J.SaveToFile(DemoFile('_data.json'));
  finally
    J.Free;
  end;
end;

procedure TMotionDemoHost.FlushLog;
begin
  { Trace already appends every line with its own timestamp, so flushing must
    never rewrite the file: rewriting would throw the timestamped history away
    and leave only the last batch of status lines.  The only job left here is
    to make sure a run that logged nothing still leaves an empty log behind. }
  if not TFile.Exists(DemoFile('_run.log')) then
      TFile.WriteAllText(DemoFile('_run.log'), '', TEncoding.UTF8);
end;

procedure TMotionDemoHost.WriteExitArtifacts;
var
  Shot: TBitmap;
  W, H: Integer;
begin
  if FExitFilesDone then
      Exit;
  FExitFilesDone := True;
  try
    SaveDemoData;
  except
    on E: Exception do
        Trace('data:save-failed ' + E.ClassName + ': ' + E.Message);
  end;
  { The whole window, captured while it still has pixels.  PaintTo needs a
    realised window; when the form was never shown the ui-shot path has
    already written a rendered page instead. }
  if (FForm <> nil) and FForm.Visible and (FForm.ClientWidth > 2) and
    (FForm.ClientHeight > 2) then
    begin
      W := Round(FForm.ClientWidth);
      H := Round(FForm.ClientHeight);
      Shot := TBitmap.Create;
      try
        Shot.SetSize(W, H);
        if Shot.Canvas.BeginScene then
          try
            FForm.PaintTo(Shot.Canvas);
          finally
            Shot.Canvas.EndScene;
          end;
        Shot.SaveToFile(DemoFile('_screen.png'));
        Trace('status: snapshot=_screen.png bytes=' +
          IntToStr(TFile.GetSize(DemoFile('_screen.png'))));
      finally
        Shot.Free;
      end;
    end;
  FlushLog;
end;

procedure TMotionDemoHost.FormCloseHandler(Sender: TObject;
  var Action: TCloseAction);
begin
  WriteExitArtifacts;
end;

function TMotionDemoHost.UsesAutomation: Boolean;
begin
  Result := FAutoMode or (FUiShot <> '');
end;

procedure TMotionDemoHost.ParseCommandLine;
var
  I, P, ParamIndex: Integer;
  S, Key, Value: string;
  V: Single;
begin
  I := 1;
  while I <= ParamCount do
    begin
      S := ParamStr(I);
      P := Pos('=', S);
      if P > 0 then
        begin
          Key := Copy(S, 1, P - 1);
          Value := Copy(S, P + 1, MaxInt);
        end
      else
        begin
          Key := S;
          Value := '';
          if (I < ParamCount) and (Key <> '--auto') then
            begin
              Value := ParamStr(I + 1);
              Inc(I);
            end;
        end;

      if SameText(Key, '--auto') then
          FAutoMode := True
      else if SameText(Key, '--frames') then
          FAutoFrames := Max(1, StrToIntDef(Value, 4))
      else if SameText(Key, '--ui-shot') then
        begin
          { A bare --ui-shot captures <exe>_screen.png. }
          if Value = '' then
              FUiShot := DemoFile('_screen.png')
          else
              FUiShot := Value;
        end
      else if SameText(Key, '--deck-test') then
          FDeckTest := True
      else if SameText(Key, '--speed') then
        begin
          if TryStrToFloat(Value, V) then
              FSpeed := EnsureRange(V, 0.2, 2.0);
        end
      else if SameText(Key, '--p0') or SameText(Key, '--p1') or
        SameText(Key, '--p2') then
        begin
          if TryStrToFloat(Value, V) then
            begin
              ParamIndex := Ord(Key[4]) - Ord('0');
              if (FScene <> nil) and (ParamIndex >= 0) and
                (ParamIndex < FScene.LiveParamCount) then
                  FParam[ParamIndex] := EnsureRange(V,
                    FScene.LiveParams[ParamIndex].Min,
                    FScene.LiveParams[ParamIndex].Max);
            end;
        end;
      Inc(I);
    end;

  { Only the file name is logged: the log must not carry the machine's
    directory layout, and the file always sits next to the exe anyway. }
  Trace(Format('host:cli auto=%s frames=%d ui=%s p0=%.3f p1=%.3f p2=%.3f',
    [BoolToStr(FAutoMode, True), FAutoFrames, ExtractFileName(FUiShot),
     FParam[0], FParam[1], FParam[2]]));
end;

procedure TMotionDemoHost.FillContext(out Ctx: TDemoContext;
  const AWidth, AHeight: Integer; const ATime: Double;
  const AIndex, ACount: Integer; const ALive: Boolean);
var
  I: Integer;
begin
  Ctx.Width := AWidth;
  Ctx.Height := AHeight;
  Ctx.Time := ATime;
  Ctx.SceneIndex := AIndex;
  Ctx.SceneCount := ACount;
  Ctx.LiveActive := ALive;
  for I := 0 to 2 do
      Ctx.LiveParam[I] := FParam[I];
end;

function TMotionDemoHost.RenderInto(AEngine: TDrawEngine): Boolean;
var
  Ctx: TDemoContext;
begin
  Result := False;
  if (AEngine = nil) or (FScene = nil) then
      Exit;
  FillContext(Ctx, DEMO_WIDTH, DEMO_HEIGHT, FTime, FFrameIndex, FAutoFrames,
    False);
  AEngine.ViewOptions := [];
  AEngine.FillBox(RectV2(-2, -2, DEMO_WIDTH + 2, DEMO_HEIGHT + 2), BgColor);
  FScene.Render(AEngine, Ctx);
  AEngine.Flush;
  Result := True;
end;

function TMotionDemoHost.RunAutomation: Boolean;
var
  I: Integer;
  Bmp: TBitmap;
  Intf: TDrawEngineInterface_FMX;
  Eng: TDrawEngine;
  FileName: string;
  SW: TStopwatch;
  Phase: Integer;
begin
  Result := UsesAutomation;
  if not Result then
      Exit;

  if FUiShot <> '' then
    begin
      { The still must show the page a human sees, deck included, so the window
        is realised and painted first and the capture is a PaintTo of the live
        form.  The offscreen render is kept as the fallback for a headless
        session where no window can be shown. }
      FTime := PHASE_PERIOD;
      FFrameIndex := 1;
      FAutoFrames := 1;
      if FForm <> nil then
        begin
          FForm.Show;
          { FMX has no TForm.Repaint; invalidate and let the message pump do
            the actual painting before the window is grabbed. }
          FForm.Invalidate;
          for I := 1 to 60 do
              Application.HandleMessage;          if CaptureWindow(FUiShot) then
            begin
              LogStatus(Format('ui_shot=%s bytes=%d',
                [ExtractFileName(FUiShot), TFile.GetSize(FUiShot)]));
              SaveDemoData;
              LogReport;
              LogStatus(Format('exit frames=1 code=%d', [FExitCode]));
              FlushLog;
              Exit;
            end;
          LogStatus('ui_shot_window_failed, falling back to an offscreen render');
        end;
      Bmp := TBitmap.Create;
      Intf := TDrawEngineInterface_FMX.Create;
      Eng := TDrawEngine.Create;
      try
        Bmp.SetSize(DEMO_WIDTH, DEMO_HEIGHT);
        Bmp.Canvas.Font.Family := 'Segoe UI';
        Bmp.Canvas.Font.Size := 14;
        Intf.SetSurface(Bmp.Canvas, Bmp);
        Eng.DrawInterface := Intf;
        Eng.SetSize;
        Eng.ViewOptions := [];
        if RenderInto(Eng) then
          begin
            Bmp.SaveToFile(FUiShot);
            if TFile.Exists(FUiShot) then
                LogStatus('ui_shot=' + ExtractFileName(FUiShot))
            else
              begin
                FExitCode := 1;
                LogStatus('ui_shot_missing=' + FUiShot);
              end;
          end
        else
          begin
            FExitCode := 1;
            LogStatus('ui_shot_render_failed');
          end;
      finally
        Eng.Free;
        Intf.Free;
        Bmp.Free;
      end;
      SaveDemoData;
      { The still is rendered through the same path as the frames, so its log
        states what the page computed as well; a screenshot without numbers
        cannot be verified. }
      LogReport;
      LogStatus(Format('exit frames=1 code=%d', [FExitCode]));
      FlushLog;
      Exit;
    end;

  { Identity first, so a log can be attributed even when the run dies early. }
  if FScene <> nil then
    begin
      LogStatus('scene=' + FScene.Meta.FileBase);
      LogStatus('title=' + FScene.Meta.Title);
    end;
  LogStatus(Format('param0=%.3f param1=%.3f param2=%.3f',
    [FParam[0], FParam[1], FParam[2]]));

  Bmp := TBitmap.Create;
  Intf := TDrawEngineInterface_FMX.Create;
  Eng := TDrawEngine.Create;
  SW := TStopwatch.StartNew;
  try
    Bmp.SetSize(DEMO_WIDTH, DEMO_HEIGHT);
    Bmp.Canvas.Font.Family := 'Segoe UI';
    Bmp.Canvas.Font.Size := 14;
    Intf.SetSurface(Bmp.Canvas, Bmp);
    Eng.DrawInterface := Intf;
    Eng.SetSize;
    Eng.ViewOptions := [];

    try
      for I := 0 to FAutoFrames - 1 do
        begin
          FFrameIndex := I + 1;
          { Fixed capture times: frame N is the same phase in every run. }
          FTime := PHASE_PERIOD * (I + 1);
          if not RenderInto(Eng) then
            begin
              FExitCode := 1;
              LogStatus(Format('render_failed frame=%d', [I]));
              Break;
            end;
          FileName := DemoFile(Format('_frame_%.2d.png', [I]));
          Bmp.SaveToFile(FileName);
          { The phase is reported next to the file so a PNG can be matched to
            the analysis that produced it without guessing from the clock. }
          Phase := Trunc(FTime / PHASE_PERIOD);
          if (FScene <> nil) and (FScene.PhaseCount > 0) then
              Phase := Phase mod FScene.PhaseCount;
          if TFile.Exists(FileName) then
              LogStatus(Format('frame=%.2d phase=%d file=%s bytes=%d',
                [I, Phase, ExtractFileName(FileName),
                 TFile.GetSize(FileName)]))
          else
            begin
              FExitCode := 1;
              LogStatus(Format('frame_%.2d missing after save: %s',
                [I, FileName]));
            end;
        end;

      { The scene states what it measured; this is the part that makes a run
        verifiable instead of merely pretty. }
      LogReport;
      LogStatus(Format('render_ms=%d', [SW.ElapsedMilliseconds]));
      LogStatus(Format('auto_complete frames=%d exit=%d',
        [FAutoFrames, FExitCode]));
    except
      on E: Exception do
        begin
          FExitCode := 1;
          LogStatus('exception=' + E.ClassName + ': ' + E.Message);
          LogStatus(Format('auto_complete frames=%d exit=%d',
            [FAutoFrames, FExitCode]));
        end;
    end;
  finally
    Eng.Free;
    Intf.Free;
    Bmp.Free;
  end;

  SaveDemoData;
  FlushLog;
  Trace(Format('host:auto-done exit=%d', [FExitCode]));
end;

procedure TMotionDemoHost.AttachDeck(const ADeck: TMotionDeck);
var
  I: Integer;
begin
  FDeck := ADeck;
  for I := 0 to 2 do
    begin
      if (FDeck.ParamBar[I] = nil) then
          Continue;
      if (FScene = nil) or (I >= FScene.LiveParamCount) then
        begin
          { A row with no scene parameter behind it is hidden: a slider that
            moves nothing is worse than no slider at all. }
          FDeck.ParamBar[I].Visible := False;
          if FDeck.ParamValue[I] <> nil then
              FDeck.ParamValue[I].Visible := False;
          if FDeck.ParamName[I] <> nil then
              FDeck.ParamName[I].Visible := False;
          Continue;
        end;
      { Range first, then value, then the handler: assigning Value fires
        OnChange, and a handler bound too early would clamp the value it is
        being told about. }
      FDeck.ParamBar[I].Min := FScene.LiveParams[I].Min;
      FDeck.ParamBar[I].Max := FScene.LiveParams[I].Max;
      FDeck.ParamBar[I].Value := FParam[I];
      { The .fmx normally wires OnChange to the form forwarder.  Only when a
        deck arrives without that wiring does the host bind itself, so a deck
        can never be silently inert. }
      if not Assigned(FDeck.ParamBar[I].OnChange) then
          FDeck.ParamBar[I].OnChange := DeckBarChange;
      if FDeck.ParamName[I] <> nil then
          FDeck.ParamName[I].Text := FScene.LiveParams[I].Name;
    end;

  if FDeck.SpeedBar <> nil then
    begin
      FDeck.SpeedBar.Min := 0.2;
      FDeck.SpeedBar.Max := 2.0;
      FDeck.SpeedBar.Value := FSpeed;
      if not Assigned(FDeck.SpeedBar.OnChange) then
          FDeck.SpeedBar.OnChange := DeckSpeedChange;
    end;
  if FDeck.AnimateCheck <> nil then
    begin
      FDeck.AnimateCheck.IsChecked := FAnimate;
      if not Assigned(FDeck.AnimateCheck.OnChange) then
          FDeck.AnimateCheck.OnChange := DeckAnimateChange;
    end;
  if (FDeck.ResetButton <> nil) and (not Assigned(FDeck.ResetButton.OnClick)) then
      FDeck.ResetButton.OnClick := DeckResetClick;
  if (FDeck.SnapshotButton <> nil) and
    (not Assigned(FDeck.SnapshotButton.OnClick)) then
      FDeck.SnapshotButton.OnClick := DeckSnapshotClick;
  if (FDeck.ExitButton <> nil) and (not Assigned(FDeck.ExitButton.OnClick)) then
      FDeck.ExitButton.OnClick := DeckExitClick;

  if not FDeckClockLive then
    begin
      FDeckClock := TStopwatch.StartNew;
      FDeckClockLive := True;
    end;
  FDeckMark := FDeckClock.ElapsedMilliseconds;
  FDeckTicks := 0;
  DeckRefresh;
  Trace('deck:attached params=' + IntToStr(FScene.LiveParamCount));
end;

procedure TMotionDemoHost.DeckRefresh;
var
  I: Integer;
  Span: Single;
  S: string;
begin
  if FScene = nil then
      Exit;
  for I := 0 to 2 do
    begin
      if (FDeck.ParamValue[I] = nil) or (I >= FScene.LiveParamCount) then
          Continue;
      { Decimal places follow the declaration: a suffix means a pixel count,
        with no decimals.  Otherwise the value is a coefficient: integral
        switches such as sub pixel keep 0 decimals, wide ranges keep 1 and
        narrow thresholds keep 3. }
      Span := FScene.LiveParams[I].Max - FScene.LiveParams[I].Min;
      if (FScene.LiveParams[I].Suffix <> '') or
         ((Span <= 1.5) and (Abs(FParam[I] - Round(FParam[I])) < 1E-4)) then
          S := Format('%.0f%s', [FParam[I], FScene.LiveParams[I].Suffix])
      else if Span >= 4 then
          S := Format('%.1f%s', [FParam[I], FScene.LiveParams[I].Suffix])
      else
          S := Format('%.3f%s', [FParam[I], FScene.LiveParams[I].Suffix]);
      FDeck.ParamValue[I].Text := S;
    end;
  if FDeck.SpeedValue <> nil then
      FDeck.SpeedValue.Text := Format('%.2f x', [FSpeed]);
  if FDeck.AnimateCheck <> nil then
      FDeck.AnimateCheck.IsChecked := FAnimate;
end;

procedure TMotionDemoHost.DeckBarChange(Sender: TObject);
var
  I: Integer;
begin
  if (FScene = nil) or (Sender = nil) then
      Exit;
  for I := 0 to Min(2, FScene.LiveParamCount - 1) do
    if (FDeck.ParamBar[I] <> nil) and (Sender = FDeck.ParamBar[I]) then
      begin
        FParam[I] := EnsureRange(FDeck.ParamBar[I].Value,
          FScene.LiveParams[I].Min, FScene.LiveParams[I].Max);
        DeckRefresh;
        SaveDemoData;
        { The scene caches its analysis, so the repaint is what forces the
          rebuild with the new value. }
        if FSurface <> nil then
            FSurface.Repaint;
        Trace(Format('deck:param%d=%.4f', [I, FParam[I]]));
        Exit;
      end;
end;

procedure TMotionDemoHost.DeckSpeedChange(Sender: TObject);
begin
  if FDeck.SpeedBar = nil then
      Exit;
  FSpeed := EnsureRange(FDeck.SpeedBar.Value, 0.2, 2.0);
  DeckRefresh;
  SaveDemoData;
  Trace(Format('deck:speed=%.2f', [FSpeed]));
end;

procedure TMotionDemoHost.DeckAnimateChange(Sender: TObject);
begin
  if FDeck.AnimateCheck = nil then
      Exit;
  FAnimate := FDeck.AnimateCheck.IsChecked;
  SaveDemoData;
  Trace('deck:animate=' + BoolToStr(FAnimate, True));
end;

procedure TMotionDemoHost.DeckResetClick(Sender: TObject);
var
  I: Integer;
begin
  if FScene = nil then
      Exit;
  for I := 0 to Min(2, FScene.LiveParamCount - 1) do
      FParam[I] := FScene.LiveParams[I].Default;
  FSpeed := 1.0;
  FTime := 0;
  FFrameIndex := 0;
  FAnimate := True;
  for I := 0 to Min(2, FScene.LiveParamCount - 1) do
    if FDeck.ParamBar[I] <> nil then
      begin
        { Detach the handler while the value jumps back, otherwise the reset
          would be written down as a user edit, once per row. }
        FDeck.ParamBar[I].OnChange := nil;
        FDeck.ParamBar[I].Value := FParam[I];
        FDeck.ParamBar[I].OnChange := DeckBarChange;
      end;
  if FDeck.SpeedBar <> nil then
    begin
      FDeck.SpeedBar.OnChange := nil;
      FDeck.SpeedBar.Value := FSpeed;
      FDeck.SpeedBar.OnChange := DeckSpeedChange;
    end;
  DeckRefresh;
  SaveDemoData;
  if FSurface <> nil then
      FSurface.Repaint;
  Trace('deck:reset');
end;

procedure TMotionDemoHost.DeckSnapshotClick(Sender: TObject);
var
  FileName: string;
begin
  Inc(FShotIndex);
  FileName := DemoFile(Format('_shot_%.2d.png', [FShotIndex]));
  if CaptureWindow(FileName) then
      LogStatus(Format('snapshot=%s bytes=%d',
        [ExtractFileName(FileName), TFile.GetSize(FileName)]))
  else
      LogStatus('snapshot_failed=' + FileName);
end;

procedure TMotionDemoHost.DeckExitClick(Sender: TObject);
begin
  { Application.Terminate skips OnClose, so the exit files are written here
    while the window still has pixels to capture. }
  WriteExitArtifacts;
  if FForm <> nil then
      FForm.Close;
end;

function TMotionDemoHost.DeckTestPending: Boolean;
begin
  Result := FDeckTest;
end;

procedure TMotionDemoHost.RunDeckTest;
var
  I, Pumps, Failures: Integer;
  Bar: TTrackBar;
  Saved, Probe: Single;
  ShotFile, Caption: string;

  procedure Check(const AName: string; ACondition: Boolean;
    const ADetail: string);
  begin
    if ACondition then
        LogStatus('decktest:' + AName + '=ok ' + ADetail)
    else
      begin
        Inc(Failures);
        LogStatus('decktest:' + AName + '=FAIL ' + ADetail);
      end;
  end;

begin
  Failures := 0;
  if FScene = nil then
    begin
      LogStatus('decktest:scene=nil');
      Exit;
    end;
  if (FForm = nil) or (FDeck.ParamBar[0] = nil) then
    begin
      LogStatus('decktest:deck=missing');
      Exit;
    end;

  { The window must be laid out before a bar can report a sane track length,
    so show it and let FMX settle exactly as --ui-shot does. }
  FForm.Show;
  FForm.Invalidate;
  for Pumps := 1 to 30 do
      Application.HandleMessage;

  for I := 0 to FScene.LiveParamCount - 1 do
    begin
      Bar := FDeck.ParamBar[I];
      if Bar = nil then
        begin
          Check(Format('param%d', [I]), False, 'no bar bound');
          Continue;
        end;
      Saved := FParam[I];

      Bar.Value := FScene.LiveParams[I].Min;
      DeckBarChange(Bar);
      Check(Format('param%d_min', [I]),
        Abs(FParam[I] - FScene.LiveParams[I].Min) < 1E-3,
        Format('want %.4f got %.4f', [FScene.LiveParams[I].Min, FParam[I]]));

      Bar.Value := FScene.LiveParams[I].Max;
      DeckBarChange(Bar);
      Check(Format('param%d_max', [I]),
        Abs(FParam[I] - FScene.LiveParams[I].Max) < 1E-3,
        Format('want %.4f got %.4f', [FScene.LiveParams[I].Max, FParam[I]]));

      { The caption has to follow the value, otherwise a human reads a lie. }
      Caption := '';
      if FDeck.ParamValue[I] <> nil then
          Caption := FDeck.ParamValue[I].Text;
      Check(Format('param%d_caption', [I]),
        (FDeck.ParamValue[I] = nil) or (Caption <> ''), Caption);

      Bar.Value := Saved;
      DeckBarChange(Bar);
    end;

  if FDeck.SpeedBar <> nil then
    begin
      Probe := 1.7;
      FDeck.SpeedBar.Value := Probe;
      DeckSpeedChange(FDeck.SpeedBar);
      Check('speed', Abs(FSpeed - Probe) < 1E-2,
        Format('want %.2f got %.2f', [Probe, FSpeed]));
      FDeck.SpeedBar.Value := 1.0;
      DeckSpeedChange(FDeck.SpeedBar);
    end
  else
      Check('speed', False, 'no bar bound');

  if FDeck.AnimateCheck <> nil then
    begin
      FDeck.AnimateCheck.IsChecked := False;
      DeckAnimateChange(FDeck.AnimateCheck);
      Check('animate_off', not FAnimate, 'IsChecked=False');
      FDeck.AnimateCheck.IsChecked := True;
      DeckAnimateChange(FDeck.AnimateCheck);
      Check('animate_on', FAnimate, 'IsChecked=True');
    end
  else
      Check('animate', False, 'no check box bound');

  { Snapshot must produce a real file next to the exe. }
  FShotIndex := 0;
  ShotFile := DemoFile('_shot_01.png');
  if TFile.Exists(ShotFile) then
      TFile.Delete(ShotFile);
  DeckSnapshotClick(nil);
  Check('snapshot', TFile.Exists(ShotFile),
    Format('bytes=%d', [TFile.GetSize(ShotFile)]));

  DeckResetClick(nil);
  Check('reset',
    Abs(FParam[0] - FScene.LiveParams[0].Default) < 1E-3,
    Format('param0 want %.4f got %.4f',
      [FScene.LiveParams[0].Default, FParam[0]]));

  LogStatus(Format('decktest:done failures=%d', [Failures]));
  Trace('decktest:done');
end;

function TMotionDemoHost.CaptureWindow(const AFileName: string): Boolean;
var
  Shot: TBitmap;
begin
  Result := False;
  if (FForm = nil) or (FForm.ClientWidth < 2) or (FForm.ClientHeight < 2) then
      Exit;
  Shot := TBitmap.Create;
  try
    Shot.SetSize(Round(FForm.ClientWidth), Round(FForm.ClientHeight));
    if Shot.Canvas.BeginScene then
      try
        { PaintTo renders the live controls, so the picture contains the deck as
          well as the scene: a reader sees the same page a human sees. }
        FForm.PaintTo(Shot.Canvas);
      finally
        Shot.Canvas.EndScene;
      end;
    Shot.SaveToFile(AFileName);
    Result := TFile.Exists(AFileName) and (TFile.GetSize(AFileName) > 1024);
  finally
    Shot.Free;
  end;
end;

procedure TMotionDemoHost.PaintLive;
var
  Ctx: TDemoContext;
  W, H: Integer;
begin
  if (FScene = nil) or (FSurface = nil) then
      Exit;
  if FLiveEng = nil then
    begin
      FLiveIntf := TDrawEngineInterface_FMX.Create;
      FLiveEng := TDrawEngine.Create;
    end;
  { Re-bind on every paint: the canvas is recreated when the window is
    resized, and a stale canvas would draw into a freed surface. }
  FLiveIntf.SetSurface(FSurface.Canvas, FSurface);
  FLiveEng.DrawInterface := FLiveIntf;
  FLiveEng.SetSize;
  FLiveEng.ViewOptions := [];

  W := Round(FSurface.Width);
  H := Round(FSurface.Height);
  if (W <= 0) or (H <= 0) then
      Exit;
  FillContext(Ctx, W, H, FTime, FFrameIndex, 1, True);
  FLiveEng.FillBox(RectV2(-2, -2, W + 2, H + 2), BgColor);
  FScene.Render(FLiveEng, Ctx);
  FLiveEng.Flush;
end;

procedure TMotionDemoHost.Advance;
var
  Ms: Int64;
begin
  if FAnimate then
    begin
      FTime := FTime + 0.033 * FSpeed;
      FFrameIndex := Trunc(FTime / PHASE_PERIOD);
    end;
  { The status line is refreshed twice a second.  A caption that changes every
    tick would cost more than the frame it describes, and a human cannot read
    faster than two updates a second anyway. }
  if (FDeck.StatusLabel <> nil) and FDeckClockLive then
    begin
      Inc(FDeckTicks);
      Ms := FDeckClock.ElapsedMilliseconds - FDeckMark;
      if Ms >= 500 then
        begin
          FDeck.StatusLabel.Text := Format('%.1f FPS  /  T %.2f',
            [FDeckTicks * 1000.0 / Ms, FTime]);
          FDeckMark := FDeckClock.ElapsedMilliseconds;
          FDeckTicks := 0;
        end;
    end;
end;

end.
