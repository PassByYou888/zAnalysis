unit _334_FlyInForm;

{ _334_FlyIn - LCL form streamed from the .lfm; GLView is declared in the design file. }

{$MODE DELPHI}{$H+}

interface

uses
  Interfaces, Forms, Controls, Graphics, Classes, SysUtils, Math, ExtCtrls,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core,
  Z.DrawEngine.UI.Widgets, Z.DrawEngine.UI.Window, Z.DrawEngine.UI.Anim, Z.DrawEngine.UI.Combo,
  Z.DrawEngine.UI.Image,
  Z.DrawEngine.UI.Text,
  ZUIDemo.Host;

function CreateDemoForm(AOwner: TComponent): TForm;

implementation

{$R *.lfm}



const
  TILES = 8;

type
  TDemo = class(TZUIDemoForm)
  private
    FWin: TUIWindow;
    FAnim: TUIAnimator;
    FTiles: array[0..TILES - 1] of TUIGroupBox;
    FTimer: TTimer;
    FEase: TUICombo;
    FTog: TUIToggle;
    FWindowSlid: Boolean;
    procedure OutClick(Sender: TObject);
    procedure InClick(Sender: TObject);
    procedure ReplayClick(Sender: TObject);
    procedure WindowClick(Sender: TObject);
    procedure EaseChange(Sender: TObject);
    procedure BackdropChange(Sender: TObject);
    procedure TimerFire(Sender: TObject);
    procedure FlyInAll;
    procedure FlyOutAll;
    function Media: string;
  public
    procedure LogExc(Sender: TObject; E: Exception);
  protected
    procedure BuildScene; override;
  public
    constructor CreateNew(AOwner: TComponent; Num: Integer = 0); override;
    destructor Destroy; override;
  end;

constructor TDemo.CreateNew(AOwner: TComponent; Num: Integer);
begin
  inherited CreateNew(AOwner, Num);
  FTimer := TTimer.Create(Self);
  FTimer.Interval := 420;
  FTimer.Enabled := False;
  FTimer.OnTimer := TimerFire;
end;

destructor TDemo.Destroy;
begin
  FTimer.Enabled := False;
  FreeAndNil(FAnim);
  inherited Destroy;
end;

function EaseOf(Index: Integer): TUIEase;
begin
  case Index of
    0: Result := ueOutCubic;
    1: Result := ueOutBack;
    2: Result := ueOutElastic;
    3: Result := ueLinear;
  else
    Result := ueOutQuad;
  end;
end;

function TDemo.Media: string;
begin
  Result := ExtractFilePath(ExpandFileName(ParamStr(0))) + '..\_334_FlyIn\media\';
end;

procedure TDemo.FlyInAll;
var
  I: Integer;
  List: array of TUIView;
begin
  { Only the eight tiles travel.  The button row is the page's chrome: emptying
    the whole content area took the buttons off screen with the pieces, so the
    visitor was left looking at an empty window with nothing to press - the
    "buttons never docked" bug.  A real panel animates its content and keeps its
    controls where the hand expects them. }
  SetLength(List, TILES);
  for I := 0 to TILES - 1 do
      List[I] := FTiles[I];
  FAnim.FlyIn(List, 460, 45, EaseOf(FEase.ItemIndex), edAuto);
  Say('FLY IN - eight pieces, 45 ms apart, easing ' + FEase.Items[FEase.ItemIndex]);
end;

procedure TDemo.FlyOutAll;
var
  I: Integer;
  List: array of TUIView;
begin
  SetLength(List, TILES);
  for I := 0 to TILES - 1 do
      List[I] := FTiles[I];
  FAnim.FlyOut(List, 320, 28, ueInCubic, edAuto);
  Say('FLY OUT - each piece leaves towards its nearest edge');
end;

procedure TDemo.OutClick(Sender: TObject);
begin
  FlyOutAll;
end;

procedure TDemo.InClick(Sender: TObject);
begin
  FlyInAll;
end;

procedure TDemo.ReplayClick(Sender: TObject);
begin
  { out, a beat, in: the sequence a window runs when it opens.  Only the tiles
    move, so the buttons stay pressable throughout. }
  FlyOutAll;
  FWindowSlid := False;
  FTimer.Enabled := True;
  Say('REPLAY - out, wait, in');
end;

procedure TDemo.TimerFire(Sender: TObject);
begin
  FTimer.Enabled := False;
  FTimer.Interval := 420;
  if FWindowSlid then
    begin
      { the window itself left, so bring it back; its pieces never left home }
      FWindowSlid := False;
      FWin.SlideIn(360, ueOutCubic, edRight);
      Exit;
    end;
  FlyInAll;
end;

procedure TDemo.WindowClick(Sender: TObject);
begin
  if FAnim.Busy then
      Exit;
  { The window as a single piece: one method call, no animator in the page. }
  FWin.SlideOut(300, ueInCubic, edRight);
  FWindowSlid := True;
  FTimer.Interval := 480;
  FTimer.Enabled := True;
  Say('the window itself flies out and comes back');
end;

procedure TDemo.BackdropChange(Sender: TObject);
begin
  if FTog.Checked then
    begin
      FWin.BackgroundFit := ifFill;
      FWin.BackgroundDim := 0.42;
      FWin.BackgroundFile := Media + 'backdrop.png';
      Say('backdrop on - the picture replaces the flat window skin');
    end
  else
    begin
      FWin.BackgroundFile := '';
      Say('backdrop off - back to the plain theme skin');
    end;
end;

procedure TDemo.EaseChange(Sender: TObject);
begin
  Say('easing: ' + FEase.Items[FEase.ItemIndex] + '   -   press REPLAY to compare');
end;

procedure TDemo.BuildScene;
var
  Lb: TUILabel;
  B: TUIButton;
  I, Col, Row: Integer;
  G: TUIGroupBox;
begin
  FWin := NewWindow('FLY IN  /  pieces assemble from off screen', 16, 8, 720, 470);
  FWin.Anchors := [akLeft, akTop, akRight, akBottom];

  FAnim := TUIAnimator.Create(Scene);

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 6, 540, 20);
  Lb.Text := 'FLY OUT empties it, FLY IN assembles, REPLAY chains both.';
  FWin.Content.Add(Lb);

  FTog := TUIToggle.Create;
  FTog.Caption := 'backdrop';
  FTog.Bounds := R(578, 4, 126, 24);
  FTog.Checked := True;
  FTog.OnChange := BackdropChange;
  FWin.Content.Add(FTog);

  { Open with the picture already on: the point of this page is that a window
    skin can be a photo instead of a flat fill. The toggle drops back to the
    plain theme, so both states are one click apart. }
  FWin.BackgroundFit := ifFill;
  FWin.BackgroundDim := 0.42;
  FWin.BackgroundFile := Media + 'backdrop.png';

  for I := 0 to TILES - 1 do
    begin
      Col := I mod 4;
      Row := I div 4;
      G := TUIGroupBox.Create;
      G.Caption := 'SLOT ' + IntToStr(I + 1);
      G.Bounds := R(16 + Col * 174, 40 + Row * 142, 160, 128);
      G.Card := True;
      G.Anchors := [akLeft, akTop];
      FWin.Content.Add(G);
      FTiles[I] := G;

      Lb := TUILabel.Create;
      Lb.Bounds := R(12, 26, 136, 20);
      Lb.Text := 'piece ' + IntToStr(I + 1);
      G.Add(Lb);

      Lb := TUILabel.Create;
      Lb.Bounds := R(12, 50, 136, 18);
      Lb.Text := 'flies to (x, y)';
      G.Add(Lb);
    end;

  B := TUIButton.Create;
  B.Caption := 'FLY OUT';
  B.Bounds := R(16, 344, 120, 36);
  B.Anchors := [akLeft, akBottom];
  B.OnClick := OutClick;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'FLY IN';
  B.Bounds := R(146, 344, 120, 36);
  B.Anchors := [akLeft, akBottom];
  B.OnClick := InClick;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'REPLAY';
  B.Bounds := R(276, 344, 120, 36);
  B.Anchors := [akLeft, akBottom];
  B.OnClick := ReplayClick;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'WINDOW';
  B.Bounds := R(406, 344, 120, 36);
  B.Anchors := [akLeft, akBottom];
  B.OnClick := WindowClick;
  FWin.Content.Add(B);

  Lb := TUILabel.Create;
  Lb.Bounds := R(536, 316, 168, 18);
  Lb.Anchors := [akLeft, akRight, akBottom];
  Lb.Text := 'easing';
  FWin.Content.Add(Lb);

  FEase := TUICombo.Create;
  FEase.Bounds := R(536, 336, 168, 32);
  FEase.Anchors := [akLeft, akRight, akBottom];
  FEase.OnChange := EaseChange;
  FWin.Content.Add(FEase);
  FEase.Items.Add('out-cubic');
  FEase.Items.Add('out-back');
  FEase.Items.Add('out-elastic');
  FEase.Items.Add('linear');
  FEase.Items.Add('out-quad');
  FEase.ItemsChanged;
  FEase.ItemIndex := 0;

  { Homes are what makes IN work twice: after OUT the pieces are off screen and
    their current rectangles are no longer where they belong. }
  { Capture the layout once, in both animators, so IN after OUT returns to the
    design position rather than to wherever the exit left the pieces. }
  FAnim.RememberHomeOf(FWin.Content);
  FWin.Animator.RememberHomeOf(FWin.Content);
  FWin.AssembleIn(520, 55, ueOutBack, edAuto);
  Say('the page assembles on open - press FLY OUT / FLY IN / REPLAY / WINDOW');
end;

procedure TDemo.LogExc(Sender: TObject; E: Exception);
begin
  WriteLn('EXCEPTION ', E.ClassName, ': ', E.Message);
  Flush(Output);
end;

function CreateDemoForm(AOwner: TComponent): TForm;
begin
  Result := TDemo.Create(AOwner);
end;

end.
