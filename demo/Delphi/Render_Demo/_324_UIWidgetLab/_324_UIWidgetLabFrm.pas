unit _324_UIWidgetLabFrm;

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
    FWinA, FWinB, FWinC: TUIWindow;
    FBtn1, FBtn2, FBtn3: TUIButton;
    FTog1: TUIToggle;
    FRadio: TUIRadioGroup;
    FSlider: TUISlider;
    FProg: TUIProgress;
    FEdit: TUIEdit;
    FList: TUIList;
    FCombo: TUICombo;
    FLblState: TUILabel;
    FDone: array [0 .. 9] of Boolean;
    FRobotOff: Boolean;
    FPendingCClose: Boolean;
    FBtnClicks, FClosed: Integer;
    FBuildMs, FPaintMs: Double;
    function AB(const V: TUIView): TUIRect;
    procedure BuildUI(const AW, AH: Single);
    procedure DropUI;
    procedure ClickAt(const X, Y: Single);
    procedure Robot(const T: Double);
    procedure CloseC(Sender: TObject);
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
  T_324_UIWidgetLabForm = class(TForm)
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
  _324_UIWidgetLabForm: T_324_UIWidgetLabForm;

implementation

{$R *.fmx}

const
  UIX = 20;
  UIY = 74;
  RAIL = 380;

constructor TUIWindowScene.Create;
begin
  Meta.FileBase := '_324_UIWidgetLab';
  Meta.Title := 'WIDGET DECK';
  Meta.Subtitle := 'every widget family of the UI layer on one page, driven by a scripted pointer';
  Meta.Description :=
    'buttons, toggle, radio group, slider, progress, edit, virtual list and combo live in three frames; the robot presses each one and the report carries the state it left behind';

  inherited Create(Meta);

  SetLiveParamSpec(0, 'SCRIPT', 0, 1, 1, '');
  SetLiveParamSpec(1, 'SLIDER', 0, 100, 75, '%');
  SetLiveParamSpec(2, 'ROWS', 10, 80, 40, '');

  PhaseCount := 1;
  FBtnClicks := 0;
  FClosed := 0;
end;

destructor TUIWindowScene.Destroy;
begin
  DropUI;
  inherited;
end;

function TUIWindowScene.AB(const V: TUIView): TUIRect;
begin
  if V = nil then
      Result := UIRectWH(0, 0, 0, 0)
  else
      Result := V.ScreenRect;
end;

procedure TUIWindowScene.DropUI;
begin
  if FUi <> nil then
    begin
      FWinA := nil;
      FWinB := nil;
      FWinC := nil;
      FBtn1 := nil;
      FBtn2 := nil;
      FBtn3 := nil;
      FTog1 := nil;
      FRadio := nil;
      FSlider := nil;
      FProg := nil;
      FEdit := nil;
      FList := nil;
      FCombo := nil;
      FLblState := nil;
      FreeAndNil(FUi);
    end;
  FreeAndNil(FTheme);
end;

procedure TUIWindowScene.BuildUI(const AW, AH: Single);
var
  Lab: TUILabel;
  GB: TUIGroupBox;
  I: Integer;
  R: TDEColor;
begin
  DropUI;

  FUi := TUIScene.Create(AW, AH);
  FTheme := TUITheme.Dark;
  FUi.Theme := FTheme;
  FUi.AutoRaise := True;
  FUi.Root.Bounds := UIRectWH(0, 0, AW, AH);

  { ---- frame A: buttons, toggle, radios, slider, progress, edit ----------- }
  FWinA := TUIWindow.Create;
  FWinA.Title := 'CONTROL DECK';
  FWinA.Name := 'winA';
  FWinA.Bounds := UIRectWH(40, 120, 700, 620);
  FWinA.ClampToParent := True;
  FWinA.ShowClose := True;
  FWinA.Resizable := True;
  FUi.Root.Add(FWinA);

  GB := TUIGroupBox.Create;
  GB.Caption := 'BUTTONS';
  GB.Bounds := UIRectWH(16, 16, 330, 150);
  FWinA.Content.Add(GB);

  FBtn1 := TUIButton.Create;
  FBtn1.Name := 'b1';
  FBtn1.Caption := 'PRIMARY';
  FBtn1.Bounds := UIRectWH(16, 34, 140, 36);
  FBtn1.OnClick := CloseC;
  GB.Add(FBtn1);

  FBtn2 := TUIButton.Create;
  FBtn2.Name := 'b2';
  FBtn2.Caption := 'SECONDARY';
  FBtn2.Bounds := UIRectWH(170, 34, 140, 36);
  GB.Add(FBtn2);

  FBtn3 := TUIButton.Create;
  FBtn3.Name := 'b3';
  FBtn3.Caption := 'DISABLED';
  FBtn3.Enabled := False;
  FBtn3.Bounds := UIRectWH(16, 88, 294, 36);
  GB.Add(FBtn3);

  GB := TUIGroupBox.Create;
  GB.Caption := 'SELECTION';
  GB.Bounds := UIRectWH(360, 16, 320, 210);
  FWinA.Content.Add(GB);

  FTog1 := TUIToggle.Create;
  FTog1.Caption := 'AUTO RAISE';
  FTog1.Checked := False;
  FTog1.Bounds := UIRectWH(16, 32, 286, 26);
  GB.Add(FTog1);

  FRadio := TUIRadioGroup.Create;
  FRadio.Name := 'radio';
  FRadio.Bounds := UIRectWH(16, 68, 286, 124);
  FRadio.AddItem('ALPHA');
  FRadio.AddItem('BETA');
  FRadio.AddItem('GAMMA');
  FRadio.ItemIndex := 0;
  GB.Add(FRadio);

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 240, 660, 20);
  Lab.Text := 'SLIDER  /  PROGRESS';
  Lab.Size := 12;
  FWinA.Content.Add(Lab);

  FSlider := TUISlider.Create;
  FSlider.Name := 'slider';
  FSlider.Bounds := UIRectWH(16, 266, 660, 26);
  FSlider.Min := 0;
  FSlider.Max := 100;
  FSlider.Value := 0;
  FWinA.Content.Add(FSlider);

  FProg := TUIProgress.Create;
  FProg.Bounds := UIRectWH(16, 300, 660, 22);
  FProg.Value := 0;
  FProg.ShowText := True;
  FWinA.Content.Add(FProg);

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 336, 660, 20);
  Lab.Text := 'EDIT  /  CARET  /  TEXT INPUT';
  Lab.Size := 12;
  FWinA.Content.Add(Lab);

  FEdit := TUIEdit.Create;
  FEdit.Name := 'edit';
  FEdit.Bounds := UIRectWH(16, 362, 660, 34);
  FEdit.Placeholder := 'type here: the caret blinks, the glyph cache fills';
  FWinA.Content.Add(FEdit);

  FLblState := TUILabel.Create;
  FLblState.Bounds := UIRectWH(16, 410, 660, 22);
  FLblState.Text := 'state';
  FLblState.Size := 12;
  FLblState.Color := UICol(0.20, 0.80, 0.95, 1);
  FWinA.Content.Add(FLblState);

  { ---- frame B: the virtual list ----------------------------------------- }
  FWinB := TUIWindow.Create;
  FWinB.Title := 'VIRTUAL LIST';
  FWinB.Name := 'winB';
  FWinB.Bounds := UIRectWH(760, 120, 460, 420);
  FWinB.ClampToParent := True;
  FWinB.ShowClose := True;
  FWinB.Resizable := True;
  FUi.Root.Add(FWinB);

  FList := TUIList.Create;
  FList.Name := 'list';
  FList.Bounds := UIRectWH(16, 16, 428, 356);
  FList.ShowScrollbar := True;
  FList.ShowFrame := True;
  for I := 1 to 60 do
      FList.Items.Add(Format('row %02d  /  a virtual row', [I]));
  FList.ItemIndex := 0;
  FWinB.Content.Add(FList);

  { ---- frame C: the combo -------------------------------------------------- }
  FWinC := TUIWindow.Create;
  FWinC.Title := 'COMBO';
  FWinC.Name := 'winC';
  FWinC.Bounds := UIRectWH(760, 570, 460, 170);
  FWinC.ClampToParent := True;
  FWinC.ShowClose := True;
  FWinC.Resizable := True;
  FWinC.OnClose := CloseC;
  FUi.Root.Add(FWinC);

  Lab := TUILabel.Create;
  Lab.Bounds := UIRectWH(16, 16, 420, 20);
  Lab.Text := 'a drop is a menu owned by the control';
  Lab.Size := 12;
  FWinC.Content.Add(Lab);

  FCombo := TUICombo.Create;
  FCombo.Name := 'combo';
  FCombo.Bounds := UIRectWH(16, 48, 300, 32);
  FCombo.Items.Add('MERCURY');
  FCombo.Items.Add('VENUS');
  FCombo.Items.Add('EARTH');
  FCombo.Items.Add('MARS');
  FCombo.ItemIndex := 0;
  FWinC.Content.Add(FCombo);

  FUi.Invalidate;
end;

procedure TUIWindowScene.CloseC(Sender: TObject);
begin
  if Sender = FBtn1 then
    begin
      Inc(FBtnClicks);
      Exit;
    end;
  if Sender = FWinC then
      FPendingCClose := True;
end;

procedure TUIWindowScene.ClickAt(const X, Y: Single);
begin
  FUi.PointerMove(X, Y);
  FUi.PointerDown(X, Y);
  FUi.PointerUp(X, Y);
end;

procedure TUIWindowScene.Robot(const T: Double);
var
  R, G: TUIRect;
  X, Y: Single;
begin
  if (not FDone[0]) and (T >= 0.90) and (FBtn1 <> nil) then
    begin
      FDone[0] := True;
      R := AB(FBtn1);
      ClickAt((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
      ClickAt((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
    end;

  if (not FDone[1]) and (T >= 1.80) and (FTog1 <> nil) then
    begin
      FDone[1] := True;
      R := AB(FTog1);
      ClickAt(R[0, 0] + 120, (R[0, 1] + R[1, 1]) * 0.5);
    end;

  if (not FDone[2]) and (T >= 2.70) and (FRadio <> nil) then
    begin
      FDone[2] := True;
      R := AB(FRadio.Items[1]);
      ClickAt((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
    end;

  if (not FDone[3]) and (T >= 3.60) and (FSlider <> nil) then
    begin
      FDone[3] := True;
      R := AB(FSlider);
      ClickAt(R[0, 0] + (R[1, 0] - R[0, 0]) * 0.75, (R[0, 1] + R[1, 1]) * 0.5);
      if FProg <> nil then
          FProg.Value := FSlider.Value;
    end;

  if (not FDone[4]) and (T >= 4.50) and (FEdit <> nil) then
    begin
      FDone[4] := True;
      R := AB(FEdit);
      ClickAt(R[0, 0] + 40, (R[0, 1] + R[1, 1]) * 0.5);
      FUi.TextInput('Z');
      FUi.TextInput('U');
      FUi.TextInput('I');
    end;

  if (not FDone[5]) and (T >= 5.40) and (FList <> nil) then
    begin
      FDone[5] := True;
      R := AB(FList);
      ClickAt(R[0, 0] + 120, R[0, 1] + 3 * 34 + 12);
    end;

  if (not FDone[6]) and (T >= 6.30) and (FCombo <> nil) then
    begin
      FDone[6] := True;
      R := AB(FCombo);
      ClickAt((R[0, 0] + R[1, 0]) * 0.5, (R[0, 1] + R[1, 1]) * 0.5);
    end;

  if (not FDone[7]) and (T >= 7.20) and (FCombo <> nil) then
    begin
      FDone[7] := True;
      G := AB(FCombo);
      ClickAt(G[0, 0] + 40, G[1, 1] + 10 + 34 + 17);
    end;

  if (not FDone[8]) and (T >= 8.10) and (FWinB <> nil) then
    begin
      FDone[8] := True;
      R := AB(FWinB);
      FUi.PointerMove(R[0, 0] + 200, R[0, 1] + 18);
    end;
end;

procedure TUIWindowScene.Render(D: TDrawEngine; const Ctx: TDemoContext);
var
  W, H, RailX: Integer;
  Clock: TStopwatch;
  S: string;
begin
  W := Ctx.Width;
  H := Ctx.Height;

  if (FUi = nil) or (Abs(FUi.Width - W) > 1) or (Abs(FUi.Height - H) > 1) then
      BuildUI(W, H);

  FRobotOff := Ctx.LiveParam[0] < 0.5;
  Clock := TStopwatch.StartNew;
  if not FRobotOff then
      Robot(Ctx.Time);

  if FPendingCClose and (FWinC <> nil) then
    begin
      FUi.Root.Remove(FWinC);
      FreeAndNil(FWinC);
      FCombo := nil;
      FPendingCClose := False;
      Inc(FClosed);
    end;

  if FLblState <> nil then
      FLblState.Text := Format('clicks %d   radio %d   slider %.0f   text "%s"   row %d   combo %d',
      [FBtnClicks, FRadio.ItemIndex, FSlider.Value, FEdit.Text, FList.ItemIndex,
       FCombo.ItemIndex]);

  FBuildMs := Clock.Elapsed.TotalMilliseconds;

  D.FillBox(UIRectWH(0, 0, W, H), 0, FTheme.FormBg);
  DrawHeader(D, Ctx, '324 UI WIDGET', 'WIDGET DECK',
    'buttons, toggle, radio group, slider, progress, edit, virtual list and combo in one scene',
    'Z.DRAWENGINE  /  UI LAYER', 'WIDGETS  /  LIST  /  COMBO');
  D.Flush;

  Clock := TStopwatch.StartNew;
  FUi.Root.Paint(D);
  FPaintMs := Clock.Elapsed.TotalMilliseconds;
  D.Flush;

  RailX := W - 360;
  StatCard(D, UIRectWH(RailX, 120, 340, 100), 'BUTTONS', Format('%d PRESS', [FBtnClicks]),
    'a disabled button never fires', AccentColor);
  StatCard(D, UIRectWH(RailX, 232, 340, 100), 'RADIO', Format('INDEX %d', [FRadio.ItemIndex]),
    'one group, exactly one item checked', AmberColor);
  StatCard(D, UIRectWH(RailX, 344, 340, 100), 'SLIDER', Format('%.0f %%', [FSlider.Value]),
    'the progress bar mirrors the value', GreenColor);
  StatCard(D, UIRectWH(RailX, 456, 340, 100), 'LIST', Format('ROW %d', [FList.ItemIndex]),
    'sixty rows, only the visible ones paint', VioletColor);
  StatCard(D, UIRectWH(RailX, 568, 340, 100), 'COMBO', Format('INDEX %d', [FCombo.ItemIndex]),
    Format('closed %d frames', [FClosed]), PinkColor);

  S := 'the script presses every control in turn; a real click hands the pointer back';
  DrawFooter(D, Ctx, S, 'WIDGETS  /  FOCUS  /  CAPTURE');
end;

procedure TUIWindowScene.Report(const ALog: TStrings);
var
  State: string;
begin
  State := 'fail';
  if (FBtnClicks >= 2) and (FTog1.Checked) and (FRadio.ItemIndex = 1) and
    (FSlider.Value >= 70) and (FEdit.Text = 'ZUI') and (FList.ItemIndex = 3) and
    (FCombo.ItemIndex = 1) then
      State := 'ok';
  ALog.Add(Format('uiw:state=%s btn=%d tog=%d radio=%d slider=%.0f text=%s row=%d combo=%d build=%.2f paint=%.2f',
    [State, FBtnClicks, Ord(FTog1.Checked), FRadio.ItemIndex, FSlider.Value, FEdit.Text,
     FList.ItemIndex, FCombo.ItemIndex, FBuildMs, FPaintMs]));
end;

procedure TUIWindowScene.InPointerDown(X, Y: Single; Shift, Ctrl: Boolean);
begin
  if FUi = nil then Exit;
  FRobotOff := True;
  FUi.PointerDown(X, Y, pbLeft, Shift, Ctrl, False);
end;

procedure TUIWindowScene.InPointerMove(X, Y: Single; Shift: Boolean);
begin
  if FUi = nil then Exit;
  FUi.PointerMove(X, Y, Shift, False, False);
end;

procedure TUIWindowScene.InPointerUp(X, Y: Single);
begin
  if FUi = nil then Exit;
  FRobotOff := True;
  FUi.PointerUp(X, Y);
end;

procedure TUIWindowScene.InWheel(X, Y: Single; Delta: Integer);
begin
  if FUi = nil then Exit;
  FUi.PointerWheel(X, Y, Delta);
end;

procedure TUIWindowScene.InKey(Key: Word; Shift, Ctrl: Boolean);
begin
  if FUi = nil then Exit;
  FRobotOff := True;
  FUi.KeyDown(Key, Shift, Ctrl, False);
end;

procedure TUIWindowScene.InText(const S: string);
begin
  if FUi = nil then Exit;
  FUi.TextInput(S);
end;
procedure T_324_UIWidgetLabForm.FormCreate(Sender: TObject);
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

procedure T_324_UIWidgetLabForm.UiMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Single);
begin
  FLastX := X;
  FLastY := Y;
  if FScene <> nil then
      FScene.InPointerDown(X, Y, ssShift in Shift, ssCtrl in Shift);
end;

procedure T_324_UIWidgetLabForm.UiMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: Single);
begin
  FLastX := X;
  FLastY := Y;
  if FScene <> nil then
      FScene.InPointerMove(X, Y, ssShift in Shift);
end;

procedure T_324_UIWidgetLabForm.UiMouseUp(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Single);
begin
  FLastX := X;
  FLastY := Y;
  if FScene <> nil then
      FScene.InPointerUp(X, Y);
end;

procedure T_324_UIWidgetLabForm.UiMouseWheel(Sender: TObject;
  Shift: TShiftState; WheelDelta: Integer; var Handled: Boolean);
begin
  if FScene <> nil then
    begin
      FScene.InPointerMove(FLastX, FLastY, ssShift in Shift);
      FScene.InWheel(FLastX, FLastY, WheelDelta);
      Handled := True;
    end;
end;

procedure T_324_UIWidgetLabForm.UiKeyDown(Sender: TObject; var Key: Word;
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

procedure T_324_UIWidgetLabForm.FormShow(Sender: TObject);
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

procedure T_324_UIWidgetLabForm.FormDestroy(Sender: TObject);
begin
  FHost.Free;
  FHost := nil;
  FScene.Free;
  FScene := nil;
end;

procedure T_324_UIWidgetLabForm.pbScenePaint(Sender: TObject; Canvas: TCanvas);
begin
  if FHost <> nil then
      FHost.PaintLive;
end;

procedure T_324_UIWidgetLabForm.Timer1Timer(Sender: TObject);
begin
  if FHost = nil then
      Exit;
  FHost.Advance;
  pbScene.Repaint;
end;

procedure T_324_UIWidgetLabForm.DeckParamChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckBarChange(Sender);
end;

procedure T_324_UIWidgetLabForm.DeckSpeedChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSpeedChange(Sender);
end;

procedure T_324_UIWidgetLabForm.DeckAnimateChange(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckAnimateChange(Sender);
end;

procedure T_324_UIWidgetLabForm.AnimateCaptionClick(Sender: TObject);
begin
  if chkAnimate <> nil then
      chkAnimate.IsChecked := not chkAnimate.IsChecked;
end;

procedure T_324_UIWidgetLabForm.DeckResetClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckResetClick(Sender);
end;

procedure T_324_UIWidgetLabForm.DeckSnapshotClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckSnapshotClick(Sender);
end;

procedure T_324_UIWidgetLabForm.DeckExitClick(Sender: TObject);
begin
  if FHost <> nil then
      FHost.DeckExitClick(Sender);
end;

function T_324_UIWidgetLabForm.GetExitCode: Integer;
begin
  if FHost <> nil then
      Result := FHost.ExitCode
  else
      Result := 0;
end;

function T_324_UIWidgetLabForm.RunAutomation: Boolean;
begin
  Result := FHost.RunAutomation;
end;

end.