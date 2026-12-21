{ ******************************************************************************
  _322_Coord3DLab
  ------------------------------------------------------------------------------
  Shows the Z.DrawEngine.Coord3D library: a software camera that turns 3D
  points into ordinary 2D Z.DrawEngine commands.

  Three panels, one library:
    DEPTH LADDER   identical plates at increasing depth; -z is farther, so each
                   plate projects smaller. The pixel height is printed per plate.
    ORBIT SORT     a shaded box, a floor grid and axes seen through an orbit
                   camera, painted far to near with the painter algorithm.
    PICTURE PLANE  a real photograph mapped onto 3D quads: three billboards that
                   recede, plus one fixed quad standing in the world.

  The page header, panel frames, labels and readouts are plain 2D draws, which
  is the point of the library: 3D and chrome share one surface and one camera
  list, nothing else is needed.

  Files (all beside the exe, all prefixed with the exe name):
    _data.json    persisted parameters
    _run.log      append only trace
    _screen.png   the live window at exit
    _shot_NN.png  manual snapshots
    _frame_NN.png frames of an unattended run
    _photo.jpg    the photograph used by the picture panel
****************************************************************************** }
unit _322_Coord3DLabFrm;

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  System.Math, System.Math.Vectors, System.Diagnostics, System.IOUtils,
  FMX.Types, FMX.Controls, FMX.Controls.Presentation, FMX.Forms, FMX.Graphics,
  FMX.Objects, FMX.StdCtrls,
  Z.Core, Z.Geometry2D, Z.Geometry3D, Z.Json, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.FMX, Z.DrawEngine.Coord3D;

const
  DEMO_WIDTH = 1600;
  DEMO_HEIGHT = 900;
  TEXTURE_FILE = '_photo.jpg';

type
  TDemoParams = record
    Yaw: Single;
    Pitch: Single;
    Fov: Single;
    Speed: Single;
    Animate: Boolean;
  end;

  T_322_Coord3DLabForm = class(TForm)
    pbScene: TPaintBox;
    pnlSide: TRectangle;
    lblBrand: TLabel;
    lblTitle: TLabel;
    lblSub: TLabel;
    lineDivider: TRectangle;
    lblName0: TLabel;
    lblValue0: TLabel;
    tbParam0: TTrackBar;
    lblName1: TLabel;
    lblValue1: TLabel;
    tbParam1: TTrackBar;
    lblName2: TLabel;
    lblValue2: TLabel;
    tbParam2: TTrackBar;
    lblName3: TLabel;
    lblValue3: TLabel;
    tbParam3: TTrackBar;
    chkAnimate: TCheckBox;
    btnReset: TButton;
    btnSnapshot: TButton;
    btnExit: TButton;
    lblStatus: TLabel;
    lblHint: TLabel;
    lblLaw: TLabel;
    Timer1: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormCloseHandler(Sender: TObject; var Action: TCloseAction);
    procedure pbScenePaint(Sender: TObject; Canvas: TCanvas);
    procedure Timer1Timer(Sender: TObject);
    procedure ParamChanged(Sender: TObject);
    procedure AnimateChanged(Sender: TObject);
    procedure btnResetClick(Sender: TObject);
    procedure btnSnapshotClick(Sender: TObject);
    procedure btnExitClick(Sender: TObject);
  private
    FParams: TDemoParams;
    FScene: TCoord3DScene;
    FPhoto: TMRaster;
    FPhotoName: string;
    FClock: TStopwatch;
    FTime: Double;
    FFrameCount: Integer;
    FLastFpsAt: Double;
    FDisplayedFps: Single;
    FLastPrims: Integer;
    FLastCulled: Integer;
    FUpdatingUI: Boolean;
    FShown: Boolean;
    FExitFilesDone: Boolean;
    FExitCode: Integer;
    FShotIndex: Integer;
    FStatusLines: TStrings;
    FCheckOk: Boolean;
    FAutoMode: Boolean;
    FAutoFrames: Integer;
    FUiShotFile: string;
    procedure ApplyTheme;
    procedure LoadPhoto;
    procedure SyncUIFromParams;
    procedure UpdateValueLabels;

    procedure PaintLive(Canvas: TCanvas; const AWidth, AHeight: Single);
    procedure RenderPage(D: TDrawEngine; const ATime: Double);
    procedure DrawChrome(D: TDrawEngine; const ATime: Double);
    procedure DrawCounters(D: TDrawEngine);
    procedure DrawPanelFrame(D: TDrawEngine; const R: TRectV2;
      const ATitle, ANote: string; const AAccent: TDEColor);
    function SceneArea(const R: TRectV2): TRectV2;
    function PanelTint(const AIndex: Integer): TDEColor;
    procedure RenderDepthPanel(D: TDrawEngine; const R: TRectV2);
    procedure RenderOrbitPanel(D: TDrawEngine; const R: TRectV2; const ATime: Double);
    procedure RenderPicturePanel(D: TDrawEngine; const R: TRectV2);

    function OutputDirectory: string;
    function DemoFile(const ASuffix: string): string;
    function TexturePath: string;
    procedure AppendTrace(const AText: string);
    procedure LogStatus(const AText: string);
    procedure LoadDemoData;
    procedure SaveDemoData;
    procedure WriteExitArtifacts;
    procedure CaptureWindowFrame(const APrefix: string);
    procedure ApplyCommandLineOptions;
    procedure RunAutoCapture(const AFrames: Integer);
    procedure RunUiShot(const AFile: string);
    function RunSelfCheck: Boolean;
    procedure RenderSceneNow;
  public
    { Called from the .dpr before the message loop whenever an automation
      switch is present. Returns True when the run was unattended and the
      process must end immediately with ExitCode. }
    function RunAutomation: Boolean;
    property ExitCode: Integer read FExitCode;
  end;

var
  _322_Coord3DLabForm: T_322_Coord3DLabForm;

implementation

{$R *.fmx}

const
  BgColor: TDEColor = (0.043, 0.059, 0.078, 1);
  PanelColor: TDEColor = (0.059, 0.078, 0.106, 1);
  EdgeColor: TDEColor = (0.145, 0.176, 0.216, 1);
  InkColor: TDEColor = (0.929, 0.949, 0.969, 1);
  MutedColor: TDEColor = (0.533, 0.588, 0.651, 1);
  AccentColor: TDEColor = (0.200, 0.784, 0.941, 1);
  GreenColor: TDEColor = (0.290, 0.870, 0.500, 1);
  AmberColor: TDEColor = (0.960, 0.770, 0.320, 1);
  VioletColor: TDEColor = (0.655, 0.545, 0.980, 1);
  PinkColor: TDEColor = (0.957, 0.447, 0.714, 1);

function DefaultParams: TDemoParams;
begin
  Result.Yaw := 38;
  Result.Pitch := 20;
  Result.Fov := 45;
  Result.Speed := 1;
  Result.Animate := True;
end;

{ A tiny local picker keeps the status strings readable without relying on the
  optional three argument BoolToStr overload. }
function Pick(const B: Boolean; const ATrue, AFalse: string): string;
begin
  if B then
      Result := ATrue
  else
      Result := AFalse;
end;

{ ------------------------------- lifecycle -------------------------------- }

procedure T_322_Coord3DLabForm.FormCreate(Sender: TObject);
begin
  FStatusLines := TStringList.Create;
  FClock := TStopwatch.StartNew;
  FParams := DefaultParams;
  FShotIndex := 0;
  FExitCode := 0;
  FPhoto := nil;
  FPhotoName := '';
  ApplyTheme;

  { One scene object lives as long as the form: it only holds primitive records,
    so the same instance serves the live canvas and the offscreen frames. }
  FScene := TCoord3DScene.Create;
  FScene.PixelRefDepth := 9;
  FScene.FogStrength := 0;
  FScene.Ambient := 0.45;

  LoadPhoto;
  LoadDemoData;
  ApplyCommandLineOptions;
  SyncUIFromParams;

  AppendTrace('boot dir=' + OutputDirectory);
  LogStatus('exe=' + ExtractFileName(ParamStr(0)));
  LogStatus('library=Z.DrawEngine.Coord3D');
  LogStatus('texture=' + FPhotoName);
  FCheckOk := RunSelfCheck;
end;

procedure T_322_Coord3DLabForm.FormShow(Sender: TObject);
begin
  if FShown then
      Exit;
  FShown := True;
  { The automation path is driven from the .dpr before the message loop, so by
    the time the window is really shown this is a normal interactive session. }
  FClock.Reset;
  FClock.Start;
  Timer1.Enabled := True;
end;

procedure T_322_Coord3DLabForm.FormDestroy(Sender: TObject);
begin
  Timer1.Enabled := False;
  if FPhoto <> nil then
      DisposeObject(FPhoto);
  if FScene <> nil then
      DisposeObject(FScene);
  FStatusLines.Free;
end;

procedure T_322_Coord3DLabForm.FormCloseHandler(Sender: TObject; var Action: TCloseAction);
begin
  WriteExitArtifacts;
end;

procedure T_322_Coord3DLabForm.ApplyTheme;
var
  I: Integer;
  Names: array [0 .. 3] of TLabel;
  Values: array [0 .. 3] of TLabel;

  { FMX lets the platform style own the font unless StyledSettings is cleared;
    without this the labels would ignore the palette below. }
  procedure StyleText(const T: TPresentedTextControl; const ASize: Single;
    const AColor: TAlphaColor; const ABold: Boolean = False);
  begin
    T.StyledSettings := [];
    T.TextSettings.Font.Size := ASize;
    T.TextSettings.FontColor := AColor;
    if ABold then
        T.TextSettings.Font.Style := [TFontStyle.fsBold]
    else
        T.TextSettings.Font.Style := [];
  end;

  { FMX paints a button through its style object, so a dark sidebar needs the
    style's own background brush retinted; otherwise the platform style draws a
    near white block that swallows the light label text. When the style exposes
    no 'background' shape we fall back to dark text on the default button. }
  procedure StyleButton(const B: TButton; const AText: TAlphaColor);
  var
    Obj: TFmxObject;
    Shape: TShape;
  begin
    B.ApplyStyleLookup;
    Obj := B.FindStyleResource('background');
    if Obj is TShape then
      begin
        Shape := TShape(Obj);
        Shape.Fill.Color := $FF18202A;
        Shape.Stroke.Color := $FF34424F;
        Shape.Stroke.Thickness := 1;
        StyleText(B, 11, AText, True);
      end
    else
        StyleText(B, 11, $FF0B0F14, True);
  end;

begin
  { The .fmx carries the layout; colours and fonts are applied here so the
    design file stays readable and one palette drives the whole page. }
  Fill.Color := $FF0B0F14;
  pnlSide.Fill.Color := $FF0F141B;
  pnlSide.Stroke.Color := $FF252D37;
  lineDivider.Fill.Color := $FF252D37;
  lineDivider.Stroke.Thickness := 0;

  StyleText(lblBrand, 10, $FF33C8F0, True);
  StyleText(lblTitle, 22, $FFEDF2F7, True);
  StyleText(lblSub, 11, $FF8896A6);
  lblSub.TextSettings.WordWrap := True;

  Names[0] := lblName0;
  Names[1] := lblName1;
  Names[2] := lblName2;
  Names[3] := lblName3;
  Values[0] := lblValue0;
  Values[1] := lblValue1;
  Values[2] := lblValue2;
  Values[3] := lblValue3;
  for I := 0 to 3 do
    begin
      StyleText(Names[I], 10, $FF8896A6, True);
      StyleText(Values[I], 11, $FFEDF2F7);
      Values[I].TextSettings.HorzAlign := TTextAlign.Trailing;
    end;

  StyleText(chkAnimate, 11, $FFEDF2F7);
  StyleButton(btnReset, $FFEDF2F7);
  StyleButton(btnSnapshot, $FFEDF2F7);
  StyleButton(btnExit, $FFEDF2F7);

  StyleText(lblStatus, 10, $FF33C8F0);
  lblStatus.TextSettings.WordWrap := True;
  StyleText(lblHint, 10, $FF6C7A8A);
  lblHint.TextSettings.WordWrap := True;
  StyleText(lblLaw, 10, $FF8896A6);
  lblLaw.TextSettings.WordWrap := True;
end;

procedure T_322_Coord3DLabForm.LoadPhoto;
begin
  { The photograph sits beside the exe and is addressed relative to ParamStr(0),
    so the exe plus its file can be copied anywhere. A missing picture is not
    fatal: the picture panel then draws its placeholder frame. }
  if FPhoto <> nil then
    begin
      DisposeObject(FPhoto);
      FPhoto := nil;
    end;
  FPhotoName := 'missing';
  if not FileExists(TexturePath) then
    begin
      LogStatus('texture_missing=' + ExtractFileName(TexturePath));
      Exit;
    end;
  try
    FPhoto := NewRasterFromFile(TexturePath);
    if (FPhoto <> nil) and (FPhoto.Width > 0) then
        FPhotoName := Format('%s %dx%d', [ExtractFileName(TexturePath),
          FPhoto.Width, FPhoto.Height])
    else
      begin
        if FPhoto <> nil then
            DisposeObject(FPhoto);
        FPhoto := nil;
        FPhotoName := 'load-failed';
      end;
  except
    on E: Exception do
      begin
        FPhoto := nil;
        FPhotoName := 'error:' + E.Message;
      end;
  end;
end;

{ ------------------------------- parameters ------------------------------- }

procedure T_322_Coord3DLabForm.SyncUIFromParams;
begin
  FUpdatingUI := True;
  try
    tbParam0.Value := FParams.Yaw;
    tbParam1.Value := FParams.Pitch;
    tbParam2.Value := FParams.Fov;
    tbParam3.Value := FParams.Speed;
    chkAnimate.IsChecked := FParams.Animate;
  finally
    FUpdatingUI := False;
  end;
  UpdateValueLabels;
end;

procedure T_322_Coord3DLabForm.UpdateValueLabels;
begin
  lblValue0.Text := Format('%.0f deg', [FParams.Yaw]);
  lblValue1.Text := Format('%.0f deg', [FParams.Pitch]);
  lblValue2.Text := Format('%.0f deg', [FParams.Fov]);
  lblValue3.Text := Format('%.2f x', [FParams.Speed]);
end;

procedure T_322_Coord3DLabForm.ParamChanged(Sender: TObject);
begin
  if FUpdatingUI then
      Exit;
  FParams.Yaw := C3DClampF(tbParam0.Value, -180, 180);
  FParams.Pitch := C3DClampF(tbParam1.Value, -70, 70);
  FParams.Fov := C3DClampF(tbParam2.Value, 25, 90);
  FParams.Speed := C3DClampF(tbParam3.Value, 0.2, 2.0);
  UpdateValueLabels;
  RenderSceneNow;
end;

procedure T_322_Coord3DLabForm.AnimateChanged(Sender: TObject);
begin
  if FUpdatingUI then
      Exit;
  FParams.Animate := chkAnimate.IsChecked;
end;

procedure T_322_Coord3DLabForm.btnResetClick(Sender: TObject);
begin
  FParams := DefaultParams;
  FTime := 0;
  FClock.Reset;
  FClock.Start;
  SyncUIFromParams;
  RenderSceneNow;
  LogStatus('params=reset');
end;

procedure T_322_Coord3DLabForm.btnSnapshotClick(Sender: TObject);
begin
  CaptureWindowFrame('manual');
end;

procedure T_322_Coord3DLabForm.btnExitClick(Sender: TObject);
begin
  { Application.Terminate skips OnClose, so the exit files are written while the
    window still has pixels to capture. }
  WriteExitArtifacts;
  Timer1.Enabled := False;
  Application.Terminate;
end;

procedure T_322_Coord3DLabForm.Timer1Timer(Sender: TObject);
var
  Elapsed: Double;
begin
  CheckThread;
  EnginePool.Progress();
  Elapsed := FClock.ElapsedMilliseconds / 1000;
  if FParams.Animate then
      FTime := Elapsed * FParams.Speed;
  RenderSceneNow;
  Inc(FFrameCount);
  if (Elapsed - FLastFpsAt) >= 0.4 then
    begin
      if (Elapsed - FLastFpsAt) > 0 then
          FDisplayedFps := FFrameCount / (Elapsed - FLastFpsAt)
      else
          FDisplayedFps := 0;
      FLastFpsAt := Elapsed;
      FFrameCount := 0;
      lblStatus.Text := Format('%.1f FPS'#13#10'prims %d / culled %d'#13#10'check %s',
        [FDisplayedFps, FLastPrims, FLastCulled, Pick(FCheckOk, 'ok', 'FAIL')]);
    end;
end;

procedure T_322_Coord3DLabForm.RenderSceneNow;
begin
  if pbScene <> nil then
      pbScene.Repaint;
end;

procedure T_322_Coord3DLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  PaintLive(Canvas, pbScene.Width, pbScene.Height);
end;

{ ------------------------------- live paint ------------------------------- }

procedure T_322_Coord3DLabForm.PaintLive(Canvas: TCanvas;
  const AWidth, AHeight: Single);
var
  D: TDrawEngine;
  M: System.Math.Vectors.TMatrix;
  S: Single;
begin
  if (Canvas = nil) or (AWidth < 2) or (AHeight < 2) then
      Exit;

  { Clear the real control surface first: a resize must never reveal a white
    gap behind the authored page. }
  Canvas.Fill.Color := $FF0B0F14;
  Canvas.FillRect(RectF(0, 0, AWidth, AHeight), 0);

  D := TDIntf.DrawEngine_Interface.SetSurfaceAndGetDrawPool(Canvas, pbScene);
  D.ViewOptions := [];
  D.SetSize(DEMO_WIDTH, DEMO_HEIGHT);
  D.ResetCamera;

  { One uniform scale keeps the authored aspect ratio; the leftover becomes a
    centred band instead of a distorted page. }
  S := Min(AWidth / DEMO_WIDTH, AHeight / DEMO_HEIGHT);
  M := System.Math.Vectors.TMatrix.CreateScaling(S, S);
  M.m31 := (AWidth - DEMO_WIDTH * S) * 0.5;
  M.m32 := (AHeight - DEMO_HEIGHT * S) * 0.5;
  Canvas.SetMatrix(M);
  try
    D.FillBox(RectV2(-2, -2, DEMO_WIDTH + 2, DEMO_HEIGHT + 2), BgColor);
    RenderPage(D, FTime);
    D.Flush;
  finally
    Canvas.SetMatrix(System.Math.Vectors.TMatrix.Identity);
  end;
end;

{ --------------------------------- page ---------------------------------- }

procedure T_322_Coord3DLabForm.DrawChrome(D: TDrawEngine; const ATime: Double);
var
  RightX: Single;
  Stamp: string;
begin
  D.DrawText('Z.DRAWENGINE / COORD3D', 12, RectV2(62, 54, 460, 76), AccentColor, False);
  D.DrawText('3D Coordinate Lab', 44, RectV2(60, 78, 900, 148), InkColor, False);
  D.DrawText('A software camera projects 3D points into plain 2D draw commands: ' +
    'lines, faces, text and pictures, painter sorted, no GPU state.', 15,
    RectV2(62, 152, 1000, 196), MutedColor, False);

  RightX := DEMO_WIDTH - 62;
  D.DrawText('SCENE 01 / COORD3D', 12, RectV2(RightX - 300, 54, RightX, 76),
    MutedColor, False);
  Stamp := Format('t = %.2f s', [ATime]);
  D.DrawText(Stamp, 12, RectV2(RightX - 300, 78, RightX, 100), InkColor, False);
  D.DrawText('LIVE FMX CANVAS', 12, RectV2(RightX - 300, 100, RightX, 122),
    GreenColor, False);

  D.DrawText('-z points away from the eye: double the depth, half the pixel size.',
    11, RectV2(62, 858, DEMO_WIDTH - 460, 880), MutedColor, False);
end;

{ The counters belong to the frame that was just flushed, so they are printed
  after the three panels, never from DrawChrome: printing them earlier showed
  the previous frame totals, and a flat zero on the first frame. }
procedure T_322_Coord3DLabForm.DrawCounters(D: TDrawEngine);
begin
  D.DrawText(Format('camera fov %.0f deg   primitives %d   culled %d',
    [FParams.Fov, FLastPrims, FLastCulled]), 11,
    RectV2(DEMO_WIDTH - 520, 858, DEMO_WIDTH - 62, 880), MutedColor, False);
end;

procedure T_322_Coord3DLabForm.DrawPanelFrame(D: TDrawEngine; const R: TRectV2;
  const ATitle, ANote: string; const AAccent: TDEColor);
begin
  D.FillBox(R, PanelColor);
  D.DrawBox(R, EdgeColor, 1);
  D.FillBox(RectV2(R[0, 0], R[0, 1], R[0, 0] + 3, R[0, 1] + 30), AAccent);
  D.DrawText(ATitle, 13, RectV2(R[0, 0] + 16, R[0, 1] + 10, R[1, 0] - 12,
    R[0, 1] + 34), InkColor, False);
  D.DrawText(ANote, 10, RectV2(R[0, 0] + 16, R[1, 1] - 26, R[1, 0] - 12,
    R[1, 1] - 8), MutedColor, False);
end;

function T_322_Coord3DLabForm.SceneArea(const R: TRectV2): TRectV2;
begin
  Result := RectV2(R[0, 0] + 12, R[0, 1] + 42, R[1, 0] - 12, R[1, 1] - 34);
end;

{ Five fixed tints so a reader can match a plate with its legend entry without
  reading the printed number twice. }
function T_322_Coord3DLabForm.PanelTint(const AIndex: Integer): TDEColor;
begin
  case AIndex mod 5 of
    0: Result := AccentColor;
    1: Result := GreenColor;
    2: Result := AmberColor;
    3: Result := VioletColor;
    else
      Result := PinkColor;
  end;
end;

procedure T_322_Coord3DLabForm.RenderPage(D: TDrawEngine; const ATime: Double);
var
  R: TRectV2;
  AreaA, AreaB, AreaC: TRectV2;
begin
  DrawChrome(D, ATime);
  FLastPrims := 0;
  FLastCulled := 0;

  AreaA := RectV2(40, 214, 512, DEMO_HEIGHT - 70);
  AreaB := RectV2(528, 214, 1010, DEMO_HEIGHT - 70);
  AreaC := RectV2(1026, 214, 1560, DEMO_HEIGHT - 70);

  DrawPanelFrame(D, AreaA, 'DEPTH LADDER', 'same plate, five depths', AccentColor);
  DrawPanelFrame(D, AreaB, 'ORBIT / PAINTER SORT', 'shaded box, grid, axes', GreenColor);
  DrawPanelFrame(D, AreaC, 'PICTURE PLANE', 'a real photo on 3D quads', VioletColor);

  RenderDepthPanel(D, SceneArea(AreaA));
  RenderOrbitPanel(D, SceneArea(AreaB), ATime);
  RenderPicturePanel(D, SceneArea(AreaC));

  R := RectV2(40, 832, DEMO_WIDTH - 40, 852);
  D.DrawText('every panel is an independent TCoord3DViewport; each flush sorts its ' +
    'own primitives far to near and clips them to its own rectangle', 11, R,
    MutedColor, False);

  DrawCounters(D);
end;

{ ------------------------------ panel A ---------------------------------- }

procedure T_322_Coord3DLabForm.RenderDepthPanel(D: TDrawEngine; const R: TRectV2);
const
  DepthAt: array [0 .. 4] of Single = (6, 10, 14, 18, 22);
  PlateSize = 3.6;
var
  Cam: TCoord3DCamera;
  View: TCoord3DViewport;
  I, Row: Integer;
  Z, HeightPx, Lx, Ly: Single;
  Col: TDEColor;
begin
  Cam := C3DCameraScreenAligned;
  Cam.FieldOfView := FParams.Fov;
  Cam.FarPlane := 400;
  View := C3DViewport(R, Cam);

  FScene.BeginScene(View);
  FScene.FogStrength := 0.35;
  FScene.FogStart := 18;
  FScene.FogEnd := 44;
  FScene.FogColor := BgColor;

  for I := 0 to 4 do
    begin
      Z := DepthAt[I];
      Col := PanelTint(I);
      { A thin plate keeps the outline readable while the fill still shades, so
        the ladder reads as five frames of the same size at different depths. }
      FScene.AddBox(C3D(0, 0, -Z), C3D(PlateSize, PlateSize, 0.10),
        C3DAlpha(Col, 0.26), C3DAlpha(Col, 0.95), True, 1.4);
    end;

  FScene.Flush(D);
  Inc(FLastPrims, FScene.Count);
  Inc(FLastCulled, FScene.Culled);

  { The measurement is a screen space legend on purpose: it must not scale with
    the fov slider or the numbers would stop being readable. Two rows of at most
    three entries keep it clear of the plates. }
  for I := 0 to 4 do
    begin
      Row := I div 3;
      Lx := R[0, 0] + 8 + (I mod 3) * 148;
      Ly := R[1, 1] - 48 + Row * 20;
      Col := PanelTint(I);
      HeightPx := PlateSize * View.ScaleAt(DepthAt[I]);
      D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(Col, 0.95));
      D.DrawText(Format('z-%.0f  %.0f px', [DepthAt[I], HeightPx]), 11,
        RectV2(Lx + 13, Ly, Lx + 140, Ly + 18), C3DMix(Col, InkColor, 0.5), False);
    end;
end;

{ ------------------------------ panel B ---------------------------------- }

procedure T_322_Coord3DLabForm.RenderOrbitPanel(D: TDrawEngine; const R: TRectV2;
  const ATime: Double);
var
  Cam: TCoord3DCamera;
  View: TCoord3DViewport;
  I: Integer;
  Phase: Single;
  P, AxisO, AxisTarget: TVec3;
begin
  AxisTarget := C3D(0, 1.6, -14);
  Cam.SetupOrbit(AxisTarget, FParams.Yaw, FParams.Pitch, 15, FParams.Fov);
  View := C3DViewport(R, Cam);

  FScene.BeginScene(View);
  FScene.FogStrength := 0.55;
  FScene.FogStart := 16;
  FScene.FogEnd := 42;
  FScene.FogColor := BgColor;

  FScene.AddFloorGrid(C3D(0, 0, -14), 9, 1.5, C3DColor(0.22, 0.28, 0.34, 0.55), 1.0);

  { The axes have to land screen left of the hero box, and a fixed world point
    cannot do that: the whole scene turns with the yaw slider, so a world point
    that sits on the left at yaw 0 hides behind the box at yaw 38. Anchor them to
    the camera basis instead and they stay readable at every angle. }
  { Left front of the hero box, clear of the orbit ring: the walk from a world
    point to the eye basis is what keeps them on screen at any yaw or pitch. }
  AxisO := C3D(AxisTarget[0] - Cam.EyeRight[0] * 6.3 + Cam.EyeForward[0] * 4.6, 0,
    AxisTarget[2] - Cam.EyeRight[2] * 6.3 + Cam.EyeForward[2] * 4.6);
  FScene.AddAxes(AxisO, 2.0, PinkColor, GreenColor, AccentColor, 2.2);
  { Labels sit close to the origin so a passing orbit cube cannot cover them. }
  FScene.AddText('X', C3D(AxisO[0] + 1.55, 0.15, AxisO[2]), 12, PinkColor);
  FScene.AddText('Y', C3D(AxisO[0], 2.35, AxisO[2]), 12, GreenColor);
  FScene.AddText('Z', C3D(AxisO[0], 0.15, AxisO[2] + 1.55), 12, AccentColor);

  { The hero box is opaque; the painter sort resolves its six faces well enough
    because a convex body never has two faces at the same depth. }
  FScene.AddBox(C3D(0, 1.6, -14), C3D(3.2, 3.2, 3.2),
    C3DColor(0.20, 0.62, 0.95, 0.92), C3DColor(0.85, 0.95, 1.0, 0.85), True, 1.4);

  for I := 0 to 2 do
    begin
      Phase := ATime * 0.55 + I * 2.0944;
      P := C3D(Cos(Phase) * 4.6, 1.2, -14 + Sin(Phase) * 4.6);
      FScene.AddBox(P, C3D(1.1, 1.1, 1.1), C3DColor(0.98, 0.62, 0.25, 0.9),
        C3DColor(1, 0.92, 0.8, 0.8), True, 1.2);
    end;

  FScene.AddText(Format('yaw %.0f   pitch %.0f', [FParams.Yaw, FParams.Pitch]),
    C3D(0, 4.9, -14), 12, MutedColor);

  FScene.Flush(D);
  Inc(FLastPrims, FScene.Count);
  Inc(FLastCulled, FScene.Culled);
end;

{ ------------------------------ panel C ---------------------------------- }

procedure T_322_Coord3DLabForm.RenderPicturePanel(D: TDrawEngine; const R: TRectV2);
const
  PicW = 2.6;
  PicH = 1.46;
var
  Cam: TCoord3DCamera;
  View: TCoord3DViewport;
  I, Row: Integer;
  Z, X, Y, Wpx, Lx, Ly: Single;
  S, S2: TVec2;
  Dep, Sc: Single;
  Sour: TRectV2;
  Widths: array [0 .. 2] of Single;
  Depths: array [0 .. 2] of Single;
begin
  Cam := C3DCameraScreenAligned;
  Cam.FieldOfView := FParams.Fov;
  View := C3DViewport(R, Cam);

  FScene.BeginScene(View);
  FScene.FogStrength := 0.4;
  FScene.FogStart := 20;
  FScene.FogEnd := 46;
  FScene.FogColor := BgColor;

  if FPhoto <> nil then
      Sour := RectV2(0, 0, FPhoto.Width, FPhoto.Height)
  else
      Sour := RectV2(0, 0, 16, 9);

  { Three billboards of identical world size, staggered so they do not sit on
    top of each other, each one deeper than the last. }
  for I := 0 to 2 do
    begin
      case I of
        0: begin Z := 9; X := -1.75; Y := 2.4; end;
        1: begin Z := 15; X := 0.3; Y := 1.2; end;
        else begin Z := 24; X := 3.0; Y := 0; end;
      end;
      Depths[I] := Z;

      if FPhoto <> nil then
          FScene.AddPicture(FPhoto, Sour, C3D(X, Y, -Z), PicW, PicH, 0, 1, True)
      else
        begin
          { Placeholder: a framed panel so the page still explains itself when
            the photograph is missing. }
          FScene.AddBox(C3D(X, Y, -Z), C3D(PicW, PicH, 0.05),
            C3DColor(0.2, 0.2, 0.24, 0.9), VioletColor, True, 1.2);
          FScene.AddText('photo missing', C3D(X, Y, -Z), 12, MutedColor);
        end;

      Wpx := 0;
      if View.Project(C3D(X - PicW * 0.5, Y, -Z), S, Dep, Sc) and
        View.Project(C3D(X + PicW * 0.5, Y, -Z), S2, Dep, Sc) then
          Wpx := Abs(S2[0] - S[0]);
      Widths[I] := Wpx;
    end;

  { A fixed quad: not billboarded, so it stands on the world X/Y plane and the
    camera sees it at an angle. This is the picture path that needs a rotation
    angle and not just a centre. }
  if FPhoto <> nil then
      FScene.AddPicture(FPhoto, Sour, C3D(0.2, -2.3, -12), 4.6, 2.6, -10, 0.92, False)
  else
      FScene.AddBox(C3D(0.2, -2.3, -12), C3D(4.6, 2.6, 0.05),
        C3DColor(0.2, 0.2, 0.24, 0.9), VioletColor, True, 1.2);

  FScene.Flush(D);
  Inc(FLastPrims, FScene.Count);
  Inc(FLastCulled, FScene.Culled);

  { Screen space legend again: one row per billboard plus the fixed quad. }
  for I := 0 to 2 do
    begin
      Row := I;
      Lx := R[0, 0] + 8;
      Ly := R[1, 1] - 66 + Row * 19;
      D.FillBox(RectV2(Lx, Ly + 4, Lx + 9, Ly + 13), C3DAlpha(VioletColor, 0.85));
      D.DrawText(Format('billboard z-%.0f   %.0f px wide', [Depths[I], Widths[I]]),
        11, RectV2(Lx + 13, Ly, R[1, 0] - 8, Ly + 18), MutedColor, False);
    end;
  Ly := R[1, 1] - 66 + 3 * 19;
  D.FillBox(RectV2(R[0, 0] + 8, Ly + 4, R[0, 0] + 17, Ly + 13),
    C3DAlpha(AccentColor, 0.85));
  D.DrawText('fixed quad z-12   yawed -10 deg', 11,
    RectV2(R[0, 0] + 21, Ly, R[1, 0] - 8, Ly + 18), MutedColor, False);
end;

{ ------------------------------ file contract ---------------------------- }

function T_322_Coord3DLabForm.OutputDirectory: string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
end;

function T_322_Coord3DLabForm.DemoFile(const ASuffix: string): string;
begin
  Result := OutputDirectory + ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
    ASuffix;
end;

function T_322_Coord3DLabForm.TexturePath: string;
begin
  Result := OutputDirectory + ChangeFileExt(ExtractFileName(ParamStr(0)), '') +
    TEXTURE_FILE;
end;

procedure T_322_Coord3DLabForm.AppendTrace(const AText: string);
begin
  { Append only: a run that dies still leaves a usable trace behind. }
  try
    TFile.AppendAllText(DemoFile('_run.log'),
      Format('%s %s'#13#10, [FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now), AText]));
  except
    { A read only location must not take the demo down with it. }
  end;
end;

procedure T_322_Coord3DLabForm.LogStatus(const AText: string);
begin
  if FStatusLines <> nil then
      FStatusLines.Add(AText);
  AppendTrace('status: ' + AText);
end;

procedure T_322_Coord3DLabForm.LoadDemoData;
var
  J: TZ_JsonObject;
  F: string;
begin
  F := DemoFile('_data.json');
  if not FileExists(F) then
      Exit;
  J := TZ_JsonObject.Create;
  try
    J.LoadFromFile(F);
    if J.Exists('yaw') then
        FParams.Yaw := C3DClampF(J.GetFloat('yaw'), -180, 180);
    if J.Exists('pitch') then
        FParams.Pitch := C3DClampF(J.GetFloat('pitch'), -70, 70);
    if J.Exists('fov') then
        FParams.Fov := C3DClampF(J.GetFloat('fov'), 25, 90);
    if J.Exists('speed') then
        FParams.Speed := C3DClampF(J.GetFloat('speed'), 0.2, 2);
    if J.Exists('animate') then
        FParams.Animate := J.GetBool('animate');
    LogStatus('data=loaded ' + ExtractFileName(F));
  finally
    J.Free;
  end;
end;

procedure T_322_Coord3DLabForm.SaveDemoData;
var
  J: TZ_JsonObject;
begin
  J := TZ_JsonObject.Create;
  try
    J.SetString('scene', 'coord3d');
    J.SetFloat('yaw', FParams.Yaw);
    J.SetFloat('pitch', FParams.Pitch);
    J.SetFloat('fov', FParams.Fov);
    J.SetFloat('speed', FParams.Speed);
    J.SetBool('animate', FParams.Animate);
    J.SaveToFile(DemoFile('_data.json'));
  finally
    J.Free;
  end;
end;

procedure T_322_Coord3DLabForm.WriteExitArtifacts;
begin
  if FExitFilesDone then
      Exit;
  FExitFilesDone := True;
  try
    SaveDemoData;
  except
    on E: Exception do
        AppendTrace('data:save-failed ' + E.ClassName + ': ' + E.Message);
  end;
  CaptureWindowFrame('screen');
  LogStatus(Format('exit yaw=%.1f pitch=%.1f fov=%.1f speed=%.2f animate=%s',
    [FParams.Yaw, FParams.Pitch, FParams.Fov, FParams.Speed,
    BoolToStr(FParams.Animate, True)]));
end;

procedure T_322_Coord3DLabForm.CaptureWindowFrame(const APrefix: string);
var
  Shot: TBitmap;
  FileName: string;
begin
  { The whole window is captured, not only the paint box: the parameter deck is
    part of what a reader needs to see. PaintTo renders the real controls. }
  if (ClientWidth < 2) or (ClientHeight < 2) then
      Exit;
  Shot := TBitmap.Create;
  try
    try
      Shot.SetSize(Round(ClientWidth), Round(ClientHeight));
      if Shot.Canvas.BeginScene then
        try
          Self.PaintTo(Shot.Canvas);
        finally
          Shot.Canvas.EndScene;
        end;
      if SameText(APrefix, 'screen') then
          FileName := DemoFile('_screen.png')
      else
        begin
          Inc(FShotIndex);
          FileName := DemoFile(Format('_shot_%.2d.png', [FShotIndex]));
        end;
      Shot.SaveToFile(FileName);
      if FileExists(FileName) then
          LogStatus(Format('snapshot=%s bytes=%d',
            [ExtractFileName(FileName), TFile.GetSize(FileName)]))
      else
          LogStatus('snapshot_missing=' + FileName);
    except
      on E: Exception do
          LogStatus('snapshot_exception=' + E.ClassName + ': ' + E.Message);
    end;
  finally
    Shot.Free;
  end;
end;

{ ------------------------------ automation ------------------------------- }

procedure T_322_Coord3DLabForm.ApplyCommandLineOptions;
var
  I, P: Integer;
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
          { A bare switch may be followed by an operand, but never by another
            switch: without this guard "--ui-shot --yaw=25" would swallow the
            yaw option and try to save a bitmap called "--yaw=25". }
          if (I < ParamCount) and (Key <> '--auto') and
            (Copy(ParamStr(I + 1), 1, 2) <> '--') then
            begin
              Value := ParamStr(I + 1);
              Inc(I);
            end;
        end;

      if SameText(Key, '--auto') then
          FAutoMode := True
      else if SameText(Key, '--frames') then
          FAutoFrames := Max(1, StrToIntDef(Value, 3))
      else if SameText(Key, '--ui-shot') then
        begin
          if Value = '' then
              FUiShotFile := DemoFile('_screen.png')
          else
              FUiShotFile := Value;
        end
      else if SameText(Key, '--yaw') then
        begin
          if TryStrToFloat(Value, V) then
              FParams.Yaw := C3DClampF(V, -180, 180);
        end
      else if SameText(Key, '--pitch') then
        begin
          if TryStrToFloat(Value, V) then
              FParams.Pitch := C3DClampF(V, -70, 70);
        end
      else if SameText(Key, '--fov') then
        begin
          if TryStrToFloat(Value, V) then
              FParams.Fov := C3DClampF(V, 25, 90);
        end
      else if SameText(Key, '--speed') then
        begin
          if TryStrToFloat(Value, V) then
              FParams.Speed := C3DClampF(V, 0.2, 2);
        end;
      Inc(I);
    end;
  SyncUIFromParams;
end;

function T_322_Coord3DLabForm.RunAutomation: Boolean;
begin
  { Parameters may come from the file or the command line; the command line is
    applied last so an unattended run can override every control. }
  ApplyCommandLineOptions;
  Result := FAutoMode or (FUiShotFile <> '');
  if not Result then
      Exit;
  AppendTrace('automation:enter auto=' + BoolToStr(FAutoMode, True));
  if FAutoMode then
      RunAutoCapture(FAutoFrames)
  else
      RunUiShot(FUiShotFile);
  AppendTrace('automation:leave code=' + IntToStr(FExitCode));
end;

procedure T_322_Coord3DLabForm.RunAutoCapture(const AFrames: Integer);
var
  I: Integer;
  Bmp: TBitmap;
  Intf: TDrawEngineInterface_FMX;
  Eng: TDrawEngine;
  T: Double;
  FileName: string;
begin
  FStatusLines.Clear;
  LogStatus('scene=coord3d');
  LogStatus(Format('param yaw=%.1f pitch=%.1f fov=%.1f speed=%.2f',
    [FParams.Yaw, FParams.Pitch, FParams.Fov, FParams.Speed]));
  AppendTrace('auto:start dir=' + OutputDirectory);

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

    try
      for I := 0 to AFrames - 1 do
        begin
          { Fixed capture times make the frames reproducible. }
          T := 0.9 * (I + 1);
          Eng.FillBox(RectV2(-2, -2, DEMO_WIDTH + 2, DEMO_HEIGHT + 2), BgColor);
          RenderPage(Eng, T);
          Eng.Flush;
          FileName := DemoFile(Format('_frame_%.2d.png', [I]));
          Bmp.SaveToFile(FileName);
          if FileExists(FileName) then
              LogStatus(Format('frame=%.2d time=%.2f file=%s bytes=%d',
                [I, T, ExtractFileName(FileName), TFile.GetSize(FileName)]))
          else
            begin
              FExitCode := 1;
              LogStatus(Format('frame_%.2d missing', [I]));
            end;
        end;
      LogStatus(Format('auto_complete frames=%d exit=%d', [AFrames, FExitCode]));
    except
      on E: Exception do
        begin
          FExitCode := 1;
          LogStatus('exception=' + E.ClassName + ': ' + E.Message);
        end;
    end;
  finally
    Eng.Free;
    Intf.Free;
    Bmp.Free;
  end;
  SaveDemoData;
end;

procedure T_322_Coord3DLabForm.RunUiShot(const AFile: string);
var
  I: Integer;
  Shot: TBitmap;
  Target: string;
begin
  if AFile = '' then
      Target := DemoFile('_screen.png')
  else
      Target := AFile;
  Show;
  { The live path runs exactly once: show, pump, screenshot, exit. One message
    at a time, because draining a live queue in one call can spin forever. }
  AppendTrace('ui:shown');
  FClock.Reset;
  FClock.Start;
  for I := 1 to 70 do
    begin
      Application.HandleMessage;
      Sleep(5);
    end;
  AppendTrace('ui:pumped');
  Shot := TBitmap.Create;
  try
    try
      Shot.SetSize(Round(ClientWidth), Round(ClientHeight));
      if Shot.Canvas.BeginScene then
        try
          Self.PaintTo(Shot.Canvas);
        finally
          Shot.Canvas.EndScene;
        end;
      Shot.SaveToFile(Target);
      if FileExists(Target) then
          LogStatus(Format('ui_shot=%s bytes=%d',
            [ExtractFileName(Target), TFile.GetSize(Target)]))
      else
        begin
          FExitCode := 1;
          LogStatus('ui_shot_missing=' + Target);
        end;
    except
      on E: Exception do
        begin
          FExitCode := 1;
          LogStatus('ui_shot_exception=' + E.ClassName + ': ' + E.Message);
        end;
    end;
  finally
    Shot.Free;
  end;
  SaveDemoData;
  LogStatus(Format('exit yaw=%.1f pitch=%.1f fov=%.1f',
    [FParams.Yaw, FParams.Pitch, FParams.Fov]));
end;

{ ------------------------------ self check ------------------------------- }

function T_322_Coord3DLabForm.RunSelfCheck: Boolean;
var
  Cam: TCoord3DCamera;
  View: TCoord3DViewport;
  S1, S2: TVec2;
  D1, D2, Sc: Single;
  Px1, Px2, Ratio, Dist: Single;
  P, U: TVec3;
  DA, DB: Single;
  Probe: TCoord3DScene;
  I, Sorted: Integer;
  PrevDepth: Single;
  OkSort: Boolean;
begin
  Result := True;

  Cam := C3DCameraScreenAligned;
  Cam.FieldOfView := 45;
  Cam.FarPlane := 500;
  View := C3DViewport(RectV2(0, 0, 800, 600), Cam);

  { 1. The law this library exists for: at twice the depth, half the offset. }
  if View.Project(C3D(1, 0, -10), S1, D1, Sc) and
    View.Project(C3D(1, 0, -20), S2, D2, Sc) then
    begin
      Px1 := S1[0] - 400;
      Px2 := S2[0] - 400;
      if Abs(Px2) < 0.0001 then
        begin
          Result := False;
          LogStatus('check_depth_law div0');
        end
      else
        begin
          Ratio := Px1 / Px2;
          LogStatus(Format('check_depth_law ratio=%.4f expect=2.0000', [Ratio]));
          if Abs(Ratio - 2) > 0.02 then
              Result := False;
        end;
    end
  else
    begin
      Result := False;
      LogStatus('check_depth_law project-failed');
    end;

  { 2. Screen and depth round trip back to the same world point. }
  P := C3D(2, 1, -9);
  if View.Project(P, S1, D1, Sc) then
    begin
      U := View.Unproject(S1, D1);
      Dist := C3DLength(C3DSub(U, P));
      LogStatus(Format('check_unproject dist=%.5f', [Dist]));
      if Dist > 0.01 then
          Result := False;
    end
  else
    begin
      Result := False;
      LogStatus('check_unproject project-failed');
    end;

  { 3. A segment leaving the eye plane must survive as its visible half. }
  if View.ProjectSegment(C3D(0, 0, 6), C3D(0, 0, -14), S1, S2, DA, DB) then
    begin
      LogStatus(Format('check_nearclip da=%.4f db=%.4f', [DA, DB]));
      if (Abs(DA - Cam.NearPlane) > 0.001) or (Abs(DB - 14) > 0.001) then
          Result := False;
    end
  else
    begin
      Result := False;
      LogStatus('check_nearclip failed');
    end;

  { 4. The painter sort must emit the farthest primitive first. }
  Probe := TCoord3DScene.Create;
  try
    Probe.ClipToViewport := True;
    Probe.BeginScene(View);
    Probe.AddPoint(C3D(0, 0, -6), 0.06, GreenColor);
    Probe.AddPoint(C3D(0, 0, -30), 0.06, AccentColor);
    Probe.AddPoint(C3D(0, 0, -12), 0.06, AmberColor);
    Probe.SortOnly;
    OkSort := True;
    PrevDepth := 1e9;
    for I := 0 to Probe.Count - 1 do
      begin
        Sorted := Probe.SortedIndex(I);
        if Sorted < 0 then
            OkSort := False
        else
          begin
            if Probe.PrimDepth(Sorted) > PrevDepth + 0.0001 then
                OkSort := False;
            PrevDepth := Probe.PrimDepth(Sorted);
          end;
      end;
    LogStatus(Format('check_painter_order prims=%d first=%.2f last=%.2f sort=%s',
      [Probe.Count, Probe.PrimDepth(Probe.SortedIndex(0)),
      Probe.PrimDepth(Probe.SortedIndex(Probe.Count - 1)),
      Pick(OkSort, 'stable', 'broken')]));
    if not OkSort then
        Result := False;

    { 5. A box is 6 faces plus 12 edges, none of them culled in open view. }
    Probe.BeginScene(View);
    Probe.AddBox(C3D(0, 0, -12), C3D(2, 2, 2), C3DColor(0.2, 0.6, 0.9, 1),
      C3DColor(1, 1, 1, 1));
    LogStatus(Format('check_box prims=%d culled=%d', [Probe.Count, Probe.Culled]));
    if (Probe.Count <> 18) or (Probe.Culled <> 0) then
        Result := False;
  finally
    DisposeObject(Probe);
  end;

  { 6. Clipping: a segment entirely outside the rectangle must be dropped. }
  if View.ProjectSegment(C3D(60, 0, -10), C3D(80, 0, -10), S1, S2, DA, DB) then
    begin
      Probe := TCoord3DScene.Create;
      try
        Probe.BeginScene(View);
        Probe.AddSegment(C3D(60, 0, -10), C3D(80, 0, -10), GreenColor, 1);
        LogStatus(Format('check_clip count=%d culled=%d', [Probe.Count, Probe.Culled]));
        if (Probe.Count <> 0) or (Probe.Culled <> 1) then
            Result := False;
      finally
        DisposeObject(Probe);
      end;
    end
  else
      LogStatus('check_clip outside-projection-unexpected');

  LogStatus('report: coord3d:state=' + Pick(Result, 'ok', 'fail'));
end;

end.
