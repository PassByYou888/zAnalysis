unit _323_UIWindowLabFrm;

{
UI WINDOW LAB  (demo 323)
  --------------------------

  A scene root holds windows, a window holds a content panel, and the
  window frame is the cheapest proof that pointer capture works.

}

interface

uses
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  System.Variants,
  System.Math,
  System.Math.Vectors,
  System.Diagnostics,
  FMX.Types,
  FMX.Controls,
  FMX.Controls.Presentation,
  FMX.Forms,
  FMX.Graphics,
  FMX.Dialogs,
  FMX.Objects,
  FMX.StdCtrls,
  Z.Core,
  Z.Geometry2D,
  Z.MemoryRaster,
  Z.DrawEngine,
  Z.DrawEngine.FMX,
  Z.DrawEngine.Chart,
  Z.DrawEngine.Chart.Base,
  Z.DrawEngine.Chart.Axis,
  Z.DrawEngine.Chart.Series,
  Z.DrawEngine.Chart.Line,
  Z.DrawEngine.Chart.Reference,
  MotionDemo.Chrome,
  MotionDemo.Kit,
  Z.DrawEngine.UI.Types,
  Z.DrawEngine.UI.Theme,
  Z.DrawEngine.UI.Text,
  Z.DrawEngine.UI.Core,
  Z.DrawEngine.UI.Widgets,
  Z.DrawEngine.UI.Window,
  Z.DrawEngine.UI.List,
  Z.DrawEngine.UI.Popup,
  Z.DrawEngine.UI.Combo,
  MotionDemo.Host;

type
  TUIWindowScene = class(TDemoScene)
  private
    FUi: TUIScene;
    FTheme: TUITheme;
    FWinA, FWinB, FWinC, FDlg: TUIWindow;
    FBtnOpen, FBtnCount, FBtnOk, FBtnCancel: TUIButton;
    FTogRaise: TUIToggle;
    FLblRead, FLblHintA, FLblHintB: TUILabel;
    FDone: array [0 .. 15] of Boolean;
    FRobotOff, FDialogUp: Boolean;
    FPendingDlgClose, FPendingCClose: Boolean;
    FClicks, FModalPushes, FModalPops, FClosed: Integer;
    FDragDX, FDragDY, FResizeDW, FResizeDH: Single;
    FUiW, FUiH: Single;
    FBuildMs, FPaintMs: Double;
    FLastZ, FNotes, FStage: string;
    function AB(const V: TUIView): TUIRect;
    function ZIndexOf(const V: TUIView): Integer;
    function ZName: string;
    procedure BuildUI(const AW, AH: Single);
    procedure MakeDialog;
    procedure DropUI;
    procedure FlushQueue;
    procedure UpdateReadout;
    procedure ClickAt(const X, Y: Single);
    procedure DragFrom(const X0, Y0, X1, Y1: Single; const Steps: Integer);
    procedure Robot(const T: Double);
    procedure OpenDialog(Sender: TObject);
    procedure DialogOk(Sender: TObject);
    procedure DialogCancel(Sender: TObject);
    procedure CloseC(Sender: TObject);
    procedure CountClick(Sender: TObject);
    procedure RaiseToggle(Sender: TObject);
    function HitName(const X, Y: Single): string;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render(D: TDrawEngine; const Ctx: TDemoContext); override;
    procedure Report(const ALog: TStrings); override;
    procedure InPointerDown(X, Y: Single; Shift, Ctrl: Boolean);
    procedure InPointerMove(X, Y: Single; Shift: Boolean);
    procedure InPointerUp(X, Y: Single);
    procedure InWheel(X, Y: Single; Delta: Integer);
    procedure InKey(Key: Word; Shift, Ctrl: Boolean);
    procedure InText(const S: string);
  end;

  T_323_UIWindowLabForm = class(TForm)
    pbScene: TPaintBox;
    Timer1: TTimer;
    deckSidebar: TRectangle;
    lblDeckTitle: TLabel;
    lblDeckSub: TLabel;
    lblDeckScene: TLabel;
    lblDeckParams: TLabel;
    lblParam0: TLabel;
    valParam0: TLabel;
    lblParam1: TLabel;
    valParam1: TLabel;
    lblParam2: TLabel;
    valParam2: TLabel;
    lblSpeed: TLabel;
    valSpeed: TLabel;
    trkParam0: TTrackBar;
    trkParam1: TTrackBar;
    trkParam2: TTrackBar;
    trkSpeed: TTrackBar;
    chkAnimate: TCheckBox;
    lblAnimate: TLabel;
    btnReset: TButton;
    btnSnapshot: TButton;
    btnExit: TButton;
    lblStatus: TLabel;
    lblNote: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure pbScenePaint(Sender: TObject; Canvas: TCanvas);
    procedure Timer1Timer(Sender: TObject);
    procedure DeckParamChange(Sender: TObject);
    procedure DeckSpeedChange(Sender: TObject);
    procedure DeckAnimateChange(Sender: TObject);
    procedure AnimateCaptionClick(Sender: TObject);
    procedure DeckResetClick(Sender: TObject);
    procedure DeckSnapshotClick(Sender: TObject);
    procedure DeckExitClick(Sender: TObject);
  private
    FScene: TUIWindowScene;
    FHost: TMotionDemoHost;
    FLastX, FLastY: Single;
    function GetExitCode: Integer;
    procedure UiMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Single);
    procedure UiMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Single);
    procedure UiMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Single);
    procedure UiMouseWheel(Sender: TObject; Shift: TShiftState;
      WheelDelta: Integer; var Handled: Boolean);
    procedure UiKeyDown(Sender: TObject; var Key: Word; var KeyChar: WideChar;
      Shift: TShiftState);
  public
    function RunAutomation: Boolean;
    property ExitCode: Integer read GetExitCode;
  end;

var
  _323_UIWindowLabForm: T_323_UIWindowLabForm;

implementation

{$R *.fmx}

const
  UIX = 20;
  UIY = 74;
  RAIL = 380;

constructor TUIWindowScene.Create;
begin
  Meta.FileBase := '_323_UIWindowLab';
  Meta.Title := 'WINDOW MANAGER';
  Meta.Subtitle :=
    'three frames, one pointer: drag, resize, raise, close, and a modal dialog';
  Meta.Description :=
    'a scene root holds windows -> a window holds a content panel -> a press on a title bar captures the pointer -> the frame follows it -> the grip resizes, the glyph closes, a modal swallows what is behind it';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'AUTO RAISE', 0, 1, 1, '');
  SetLiveParamSpec(1, 'SCRIPT', 0, 1, 1, '');
  SetLiveParamSpec(2, 'MIN WIDTH', 320, 720, 340, 'px');

  PhaseCount := 1;
  FDragDX := 0;
  FDragDY := 0;
  FResizeDW := 0;
  FResizeDH := 0;
  FClicks := 0;
  FModalPushes := 0;
  FModalPops := 0;
  FClosed := 0;
  FLastZ := '';
end;

destructor TUIWindowScene.Destroy;
begin
  DropUI;
  inherited;
end;

function TUIWindowScene.AB(const V: TUIView): TUIRect;
begin
  if V <> nil then
      Result := V.ScreenRect
  else
      Result := UIRect(0, 0, 0, 0);
end;

function TUIWindowScene.ZIndexOf(const V: TUIView): Integer;
begin
  if (V = nil) or (FUi = nil) then
      Exit(-1);
  Result := FUi.Root.IndexOf(V);
end;

function TUIWindowScene.ZName: string;
var
  A, B: Integer;
begin
  A := ZIndexOf(FWinA);
  B := ZIndexOf(FWinB);
  if (A < 0) and (B < 0) then
      Result := 'none'
  else if (A >= 0) and (B >= 0) then
    begin
      if A > B then
          Result := 'INSPECTOR > STACK'
      else
          Result := 'STACK > INSPECTOR';
    end
  else if A >= 0 then
      Result := 'INSPECTOR'
  else
      Result := 'STACK';
end;

procedure TUIWindowScene.DropUI;
begin
  if FUi <> nil then
    begin
      if (FDlg <> nil) and (not FDialogUp) then
          FreeAndNil(FDlg);
      FWinA := nil;
      FWinB := nil;
      FWinC := nil;
      FDlg := nil;
      FBtnOpen := nil;
      FBtnCount := nil;
      FBtnOk := nil;
      FBtnCancel := nil;
      FTogRaise := nil;
      FLblRead := nil;
      FreeAndNil(FUi);
    end;
  FreeAndNil(FTheme);
end;

procedure TUIWindowScene.BuildUI(const AW, AH: Single);
var
  Lab: TUILabel;
begin
  DropUI;

  FUiW := AW - UIX - RAIL - 20;
  FUiH := AH - UIY - 74;
  if FUiW < 700 then
      FUiW := 700;
  if FUiH < 480 then
      FUiH := 480;

  FUi := TUIScene.Create(AW, AH);
  FTheme := TUITheme.Dark;
  FUi.Theme := FTheme;
  FUi.AutoRaise := True;
  FUi.Root.Bounds := UIRectWH(0, 0, AW, AH);

  { --- window A: the one with the commands --------------------------------- }
  FWinA := TUIWindow.Create;
  FWinA.Title := 'INSPECTOR';
  FWinA.Name := 'winA';
  FWinA.Bounds := UIRectWH(48, 120, 540, 350);
  FWinA.ClampToParent := True;
  FWinA.ShowClose := True;
  FWinA.Resizable := True;
  FUi.Root.Add(FWinA);

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 14, 500, 22);
  Lab.Text := 'ROOT > WINDOW > CONTENT > WIDGET';
  Lab.Size := 13;
  FWinA.Content.Add(Lab);

  FLblHintA := TUILabel.Create;
  FLblHintA.Bounds := UIRectWH(16, 38, 500, 20);
  FLblHintA.Text := 'drag the title bar, pull the corner grip, press the glyph';
  FLblHintA.Size := 12;
  FLblHintA.Color := UICol(0.52, 0.58, 0.65, 1);
  FWinA.Content.Add(FLblHintA);

  FBtnOpen := TUIButton.Create;
  FBtnOpen.Name := 'open';
  FBtnOpen.Caption := 'OPEN DIALOG';
  FBtnOpen.Bounds := UIRectWH(16, 78, 196, 36);
  FBtnOpen.OnClick := OpenDialog;
  FBtnOpen.Hint := 'a modal takes the keyboard until it is popped';
  FWinA.Content.Add(FBtnOpen);

  FBtnCount := TUIButton.Create;
  FBtnCount.Name := 'count';
  FBtnCount.Caption := 'COUNT CLICKS';
  FBtnCount.Bounds := UIRectWH(224, 78, 196, 36);
  FBtnCount.OnClick := CountClick;
  FWinA.Content.Add(FBtnCount);

  FTogRaise := TUIToggle.Create;
  FTogRaise.Caption := 'AUTO RAISE ON CLICK';
  FTogRaise.Checked := True;
  FTogRaise.Bounds := UIRectWH(16, 132, 290, 26);
  FTogRaise.OnChange := RaiseToggle;
  FWinA.Content.Add(FTogRaise);

  FLblRead := TUILabel.Create;
  FLblRead.Bounds := UIRectWH(16, 176, 500, 22);
  FLblRead.Text := 'clicks 0';
  FLblRead.Size := 12;
  FWinA.Content.Add(FLblRead);

  { --- window B: starts above A, so the raise step is visible --------------- }
  FWinB := TUIWindow.Create;
  FWinB.Title := 'LAYER STACK';
  FWinB.Name := 'winB';
  FWinB.Bounds := UIRectWH(420, 360, 440, 320);
  FWinB.ClampToParent := True;
  FWinB.ShowClose := True;
  FWinB.Resizable := True;
  FUi.Root.Add(FWinB);

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 14, 400, 22);
  Lab.Text := 'this frame starts above the inspector';
  Lab.Size := 13;
  FWinB.Content.Add(Lab);

  FLblHintB := TUILabel.Create;
  FLblHintB.Bounds := UIRectWH(16, 38, 400, 20);
  FLblHintB.Text := 'a press on a title raises that window to the top';
  FLblHintB.Size := 12;
  FLblHintB.Color := UICol(0.52, 0.58, 0.65, 1);
  FWinB.Content.Add(FLblHintB);

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 70, 400, 20);
  Lab.Text := 'z order is the child order of the root';
  Lab.Size := 12;
  FWinB.Content.Add(Lab);

  { --- window C: not resizable, closes for good ---------------------------- }
  FWinC := TUIWindow.Create;
  FWinC.Title := 'READ ONLY PANEL';
  FWinC.Name := 'winC';
  FWinC.Bounds := UIRectWH(700, 130, 400, 280);
  FWinC.ClampToParent := True;
  FWinC.ShowClose := True;
  FWinC.Resizable := True;
  FWinC.OnClose := CloseC;
  FUi.Root.Add(FWinC);
  MakeDialog;

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 14, 380, 22);
  Lab.Text := 'resizable = false';
  Lab.Size := 13;
  FWinC.Content.Add(Lab);

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 38, 380, 40);
  Lab.Text := 'the glyph only records the intent; the free happens on the next tick';
  Lab.Size := 12;
  Lab.Color := UICol(0.52, 0.58, 0.65, 1);
  FWinC.Content.Add(Lab);

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 86, 380, 20);
  Lab.Text := 'a frame may not free itself inside its own event';
  Lab.Size := 12;
  FWinC.Content.Add(Lab);

  FStage := 'readout';
  UpdateReadout;
end;

procedure TUIWindowScene.UpdateReadout;
begin
  FLastZ := ZName;
  if FLblRead <> nil then
      FLblRead.Text := Format('clicks %d    z %s    modal %d',
      [FClicks, FLastZ, FUi.ModalCount]);
end;

procedure TUIWindowScene.FlushQueue;
begin
  if FPendingDlgClose and (FDlg <> nil) then
    begin
      FUi.PopModal(FDlg);
      FUi.Root.Remove(FDlg);
      FDialogUp := False;
      FPendingDlgClose := False;
      Inc(FModalPops);
    end;
  if FPendingCClose and (FWinC <> nil) then
    begin
      FUi.Root.Remove(FWinC);
      FreeAndNil(FWinC);
      FPendingCClose := False;
      Inc(FClosed);
    end;
end;

procedure TUIWindowScene.ClickAt(const X, Y: Single);
begin
  FUi.PointerMove(X, Y);
  FUi.PointerDown(X, Y);
  FUi.PointerUp(X, Y);
end;

procedure TUIWindowScene.DragFrom(const X0, Y0, X1, Y1: Single;
  const Steps: Integer);
var
  I: Integer;
  X, Y: Single;
begin
  FUi.PointerMove(X0, Y0);
  FUi.PointerDown(X0, Y0);
  for I := 1 to Steps do
    begin
      X := X0 + (X1 - X0) * I / Steps;
      Y := Y0 + (Y1 - Y0) * I / Steps;
      FUi.PointerMove(X, Y);
    end;
  FUi.PointerUp(X1, Y1);
end;

procedure TUIWindowScene.OpenDialog(Sender: TObject);
begin
  if FDialogUp or (FDlg = nil) then
      Exit;
  FDialogUp := True;
  FUi.Root.Add(FDlg);
  FUi.PushModal(FDlg);
  FUi.RaiseView(FDlg);
  if FBtnOk <> nil then
      FUi.SetFocus(FBtnOk, frProgram);
  Inc(FModalPushes);
end;

procedure TUIWindowScene.MakeDialog;
var
  Lab: TUILabel;
begin
  FDlg := TUIWindow.Create;
  FDlg.Title := 'MODAL DIALOG';
  FDlg.Name := 'winD';
  FDlg.Bounds := UIRectWH(560, 300, 460, 240);
  FDlg.ShowClose := True;
  FDlg.Resizable := False;
  FDlg.ClampToParent := False;
  FDlg.OnClose := DialogCancel;

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 14, 420, 22);
  Lab.Text := 'every press outside this frame is swallowed';
  Lab.Size := 13;
  FDlg.Content.Add(Lab);

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 38, 420, 40);
  Lab.Text := 'the window behind it is inert until the stack is popped';
  Lab.Size := 12;
  Lab.Color := UICol(0.52, 0.58, 0.65, 1);
  FDlg.Content.Add(Lab);

  FBtnOk := TUIButton.Create;
  FBtnOk.Name := 'ok';
  FBtnOk.Caption := 'OK';
  FBtnOk.Bounds := UIRectWH(16, 110, 150, 36);
  FBtnOk.OnClick := DialogOk;
  FBtnOk.IsDefault := True;
  FDlg.Content.Add(FBtnOk);

  FBtnCancel := TUIButton.Create;
  FBtnCancel.Caption := 'CANCEL';
  FBtnCancel.Bounds := UIRectWH(180, 110, 150, 36);
  FBtnCancel.OnClick := DialogCancel;
  FDlg.Content.Add(FBtnCancel);
end;

procedure TUIWindowScene.DialogOk(Sender: TObject);
begin
  FPendingDlgClose := True;
end;

procedure TUIWindowScene.DialogCancel(Sender: TObject);
begin
  FPendingDlgClose := True;
end;

procedure TUIWindowScene.CloseC(Sender: TObject);
begin
  FPendingCClose := True;
end;

procedure TUIWindowScene.CountClick(Sender: TObject);
begin
  Inc(FClicks);
end;

procedure TUIWindowScene.RaiseToggle(Sender: TObject);
begin
  FUi.AutoRaise := FTogRaise.Checked;
end;

procedure TUIWindowScene.Robot(const T: Double);
var
  R, G, B0: TUIRect;
  W0, H0: Single;
begin
  if (not FDone[0]) and (T >= 0.90) and (FWinB <> nil) then
    begin
      FDone[0] := True;
      R := AB(FWinB);
      FUi.PointerMove(R[0, 0] + 150, R[0, 1] + 18);
    end;

  if (not FDone[1]) and (T >= 1.80) and (FWinB <> nil) then
    begin
      FDone[1] := True;
      R := AB(FWinB);
      B0 := FWinB.Bounds;
      DragFrom(R[0, 0] + 150, R[0, 1] + 18,
        R[0, 0] + 150 + 150, R[0, 1] + 18 + 64, 8);
      FDragDX := FWinB.Left - B0[0, 0];
      FDragDY := FWinB.Top - B0[0, 1];
    end;

  if (not FDone[2]) and (T >= 2.70) and (FWinA <> nil) then
    begin
      FDone[2] := True;
      R := AB(FWinA);
      ClickAt(R[0, 0] + 200, R[0, 1] + 18);
    end;

  if (not FDone[3]) and (T >= 3.60) and (FWinC <> nil) then
    begin
      FDone[3] := True;
      W0 := FWinC.Width;
      H0 := FWinC.Height;
      G := FWinC.Grip;
      DragFrom(G[1, 0] - 8, G[1, 1] - 8, G[1, 0] - 8 + 70, G[1, 1] - 8 + 50, 8);
      FResizeDW := FWinC.Width - W0;
      FResizeDH := FWinC.Height - H0;
    end;

  if (not FDone[4]) and (T >= 4.50) and (FBtnOpen <> nil) then
    begin
      FDone[4] := True;
      R := AB(FBtnOpen);
      ClickAt((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
    end;

  if (not FDone[5]) and (T >= 5.40) and (FBtnOk <> nil) and FDialogUp then
    begin
      FDone[5] := True;
      R := AB(FBtnOk);
      ClickAt((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
    end;

  if (not FDone[6]) and (T >= 6.30) and (FWinC <> nil) then
    begin
      FDone[6] := True;
      G := FWinC.CloseBox;
      ClickAt((G[0, 0] + G[1, 0]) * 0.5, (G[0, 1] + G[1, 1]) * 0.5);
    end;

  if (not FDone[7]) and (T >= 7.20) and (FBtnCount <> nil) then
    begin
      FDone[7] := True;
      R := AB(FBtnCount);
      ClickAt((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
      ClickAt((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
      ClickAt((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
    end;

  if (not FDone[8]) and (T >= 8.10) and (FTogRaise <> nil) then
    begin
      FDone[8] := True;
      R := AB(FTogRaise);
      FUi.PointerMove(R[0, 0] + 120, (R[0, 1] + R[1, 1]) * 0.5);
    end;
end;
function TUIWindowScene.HitName(const X, Y: Single): string;
var
  V: TUIView;
begin
  Result := 'nil';
  if FUi = nil then
      Exit;
  V := FUi.Root.HitTest(X, Y);
  if V <> nil then
    begin
      if V.Name <> '' then
          Result := V.Name
      else
          Result := 'unnamed';
    end;
end;
procedure TUIWindowScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  W, H, RailX: Integer;
  Clock: TStopwatch;
  NWin, TX, TY: Integer;
  S: string;
begin
  W := Ctx.Width;
  H := Ctx.Height;

  if (FUi = nil) or (Abs(FUi.Width - W) > 1) or (Abs(FUi.Height - H) > 1) then
      BuildUI(W, H);

  FStage := 'start';
  FRobotOff := Ctx.LiveParam[1] < 0.5;
  FUi.AutoRaise := Ctx.LiveParam[0] >= 0.5;
  if FTogRaise <> nil then
      FTogRaise.Checked := FUi.AutoRaise;

  Clock := TStopwatch.StartNew;
  if not FRobotOff then
      Robot(Ctx.Time);
  FlushQueue;

  if FWinA <> nil then
      FWinA.MinWidth := Ctx.LiveParam[2];
  if FWinB <> nil then
      FWinB.MinWidth := Ctx.LiveParam[2];

  FStage := 'tick';
  FUi.Tick(0.016);
  FStage := 'readout';
  UpdateReadout;
  FBuildMs := Clock.Elapsed.TotalMilliseconds;

  { page, then chrome, then the UI tree, then the side cards }
  FStage := 'paint';
  D.FillBox(UIRectWH(0, 0, W, H), 0, FTheme.FormBg);
  DrawHeader(D, Ctx, '323 UI WINDOW', 'WINDOW MANAGER',
    'three frames, one pointer: drag, resize, raise, close and a modal dialog',
    'Z.DRAWENGINE  /  UI LAYER', 'TUISCENE  /  Z-ORDER');
  D.Flush;

  Clock := TStopwatch.StartNew;
  FUi.Root.Paint(D);
  FPaintMs := Clock.Elapsed.TotalMilliseconds;
  D.Flush;

  NWin := 0;
  if FWinA <> nil then Inc(NWin);
  if FWinB <> nil then Inc(NWin);
  if FWinC <> nil then Inc(NWin);
  if FDlg <> nil then Inc(NWin);

  FStage := 'cards';
  RailX := W - RAIL + 20;
  StatCard(D, UIRectWH(RailX, UIY, RAIL - 40, 100), 'WINDOWS',
    Format('%d OPEN', [NWin]), 'frames alive inside the scene root', AccentColor);
  StatCard(D, UIRectWH(RailX, UIY + 112, RAIL - 40, 100), 'Z ORDER',
    FLastZ, 'a press on a title raises that frame', AmberColor);
  StatCard(D, UIRectWH(RailX, UIY + 224, RAIL - 40, 100), 'DRAG',
    Format('%.0f, %.0f PX', [FDragDX, FDragDY]), 'measured window delta after the drag',
    GreenColor);
  StatCard(D, UIRectWH(RailX, UIY + 336, RAIL - 40, 100), 'RESIZE',
    Format('%.0f, %.0f PX', [FResizeDW, FResizeDH]), 'grip drag, opposite corner planted',
    VioletColor);
  StatCard(D, UIRectWH(RailX, UIY + 448, RAIL - 40, 100), 'MODAL',
    Format('%d / %d', [FModalPushes, FModalPops]), 'push and pop of the modal stack',
    PinkColor);
  StatCard(D, UIRectWH(RailX, UIY + 560, RAIL - 40, 100), 'CLICKS',
    IntToStr(FClicks), Format('closed %d frames  /  paint %.2f ms', [FClosed, FPaintMs]),
    AccentColor);

  S := 'the pointer is scripted for nine seconds; a real click hands control back';
  DrawFooter(D, Ctx, S, 'CAPTURE  /  HOVER  /  FOCUS');
end;
procedure TUIWindowScene.Report(const ALog: TStrings);
var
  State, S, Th: string;
begin
  State := 'fail';
  if (Abs(FDragDX - 150) <= 2) and (Abs(FDragDY - 64) <= 2) and
    (FModalPushes = 1) and (FModalPops = 1) and (FClosed = 1) and (FClicks = 3) and
    (Abs(FResizeDW - 70) <= 2) and (Abs(FResizeDH - 50) <= 2) then
      State := 'ok';
  Th := '';
  if FTheme <> nil then
      Th := Format(' th=%.0f bg=%.0f,%.0f,%.0f', [FTheme.TitleHeight,
      FTheme.WindowBg[0] * 255, FTheme.WindowBg[1] * 255, FTheme.WindowBg[2] * 255]);
  S := Format('uiwin:state=%s drag=%.0f,%.0f resize=%.0f,%.0f clicks=%d modal=%d/%d closed=%d z=%s build=%.2f paint=%.2f',
    [State, FDragDX, FDragDY, FResizeDW, FResizeDH, FClicks, FModalPushes,
    FModalPops, FClosed, FLastZ, FBuildMs, FPaintMs]) + Th;
  if FWinA <> nil then
      S := S + Format(' A=%.0f,%.0f,%.0f,%.0f',
      [FWinA.ScreenRect[0, 0], FWinA.ScreenRect[0, 1], FWinA.ScreenRect[1, 0],
      FWinA.ScreenRect[1, 1]]);
  ALog.Add(S);
end;
procedure TUIWindowScene.InPointerDown(X, Y: Single; Shift, Ctrl: Boolean);
begin
  if FUi = nil then
      Exit;
  FRobotOff := True;
  FUi.PointerDown(X, Y, pbLeft, Shift, Ctrl, False);
end;

procedure TUIWindowScene.InPointerMove(X, Y: Single; Shift: Boolean);
begin
  if FUi = nil then
      Exit;
  FUi.PointerMove(X, Y, Shift, False, False);
end;

procedure TUIWindowScene.InPointerUp(X, Y: Single);
begin
  if FUi = nil then
      Exit;
  FRobotOff := True;
  FUi.PointerUp(X, Y);
end;

procedure TUIWindowScene.InWheel(X, Y: Single; Delta: Integer);
begin
  if FUi = nil then
      Exit;
  FUi.PointerWheel(X, Y, Delta);
end;

procedure TUIWindowScene.InKey(Key: Word; Shift, Ctrl: Boolean);
begin
  if FUi = nil then
      Exit;
  FRobotOff := True;
  FUi.KeyDown(Key, Shift, Ctrl, False);
end;

procedure TUIWindowScene.InText(const S: string);
begin
  if FUi = nil then
      Exit;
  FUi.TextInput(S);
end;


procedure T_323_UIWindowLabForm.FormCreate(Sender: TObject);
var
  Deck: TMotionDeck;
begin
  FScene := TUIWindowScene.Create;
  FHost := TMotionDemoHost.Create(Self, pbScene, FScene);

  Deck.ParamBar[0] := trkParam0;
  Deck.ParamBar[1] := trkParam1;
  Deck.ParamBar[2] := trkParam2;
  Deck.ParamValue[0] := valParam0;
  Deck.ParamValue[1] := valParam1;
  Deck.ParamValue[2] := valParam2;
  Deck.ParamName[0] := lblParam0;
  Deck.ParamName[1] := lblParam1;
  Deck.ParamName[2] := lblParam2;
  Deck.SpeedBar := trkSpeed;
  Deck.SpeedValue := valSpeed;
  Deck.AnimateCheck := chkAnimate;
  Deck.StatusLabel := lblStatus;
  Deck.ResetButton := btnReset;
  Deck.SnapshotButton := btnSnapshot;
  Deck.ExitButton := btnExit;
  FHost.AttachDeck(Deck);

  pbScene.OnMouseDown := UiMouseDown;
  pbScene.OnMouseMove := UiMouseMove;
  pbScene.OnMouseUp := UiMouseUp;
  pbScene.OnMouseWheel := UiMouseWheel;
  OnKeyDown := UiKeyDown;

  FHost.ParseCommandLine;
end;

procedure T_323_UIWindowLabForm.UiMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Single);
begin
  FLastX := X;
  FLastY := Y;
  if FScene <> nil then
      FScene.InPointerDown(X, Y, ssShift in Shift, ssCtrl in Shift);
end;

procedure T_323_UIWindowLabForm.UiMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: Single);
begin
  FLastX := X;
  FLastY := Y;
  if FScene <> nil then
      FScene.InPointerMove(X, Y, ssShift in Shift);
end;

procedure T_323_UIWindowLabForm.UiMouseUp(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Single);
begin
  FLastX := X;
  FLastY := Y;
  if FScene <> nil then
      FScene.InPointerUp(X, Y);
end;

procedure T_323_UIWindowLabForm.UiMouseWheel(Sender: TObject;
  Shift: TShiftState; WheelDelta: Integer; var Handled: Boolean);
begin
  if FScene <> nil then
    begin
      FScene.InPointerMove(FLastX, FLastY, ssShift in Shift);
      FScene.InWheel(FLastX, FLastY, WheelDelta);
      Handled := True;
    end;
end;

procedure T_323_UIWindowLabForm.UiKeyDown(Sender: TObject; var Key: Word;
  var KeyChar: WideChar; Shift: TShiftState);
begin
  if FScene = nil then
      Exit;
  if (Key = 8) or (Key = 9) or (Key = 13) or (Key = 27) or
    ((Key >= 33) and (Key <= 40)) or (Key = 46) then
      FScene.InKey(Key, ssShift in Shift, ssCtrl in Shift)
  else if (KeyChar >= ' ') and (Integer(KeyChar) <> 127) then
    begin
      FScene.InText(KeyChar);
      KeyChar := #0;
    end;
end;

procedure T_323_UIWindowLabForm.FormShow(Sender: TObject);
begin
  if FHost.UsesAutomation then
    begin
      Timer1.Enabled := False;
      Exit;
    end;
  if FHost.DeckTestPending then
    begin
      Timer1.Enabled := False;
      FHost.RunDeckTest;
      FHost.WriteExitArtifacts;
      Application.Terminate;
      Exit;
    end;
  Timer1.Enabled := True;
end;

procedure T_323_UIWindowLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_323_UIWindowLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_323_UIWindowLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_323_UIWindowLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_323_UIWindowLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_323_UIWindowLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_323_UIWindowLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_323_UIWindowLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_323_UIWindowLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_323_UIWindowLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_323_UIWindowLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_323_UIWindowLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.
