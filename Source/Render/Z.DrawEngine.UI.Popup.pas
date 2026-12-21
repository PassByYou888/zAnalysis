unit Z.DrawEngine.UI.Popup;

{
  Popup layer: the controls that appear above everything else for a moment.

    TUIMenu     - a command menu anchored at a point.  It takes the modal stack
                  while it is up, so the window behind it is inert, the first
                  press outside dismisses it, and the keyboard walks its items.
    TUIToolTip  - one line of help that appears when the pointer rests on a view
                  that carries a Hint.

  Both are ordinary views drawn with the same primitives as the rest of the
  family, so they inherit the theme, the two backends and the test harness.

  A menu is owned by whoever created it: the menu is only removed from the
  scene when it closes, never freed, so a host can keep one per command set and
  reuse it.
}

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core, Z.DrawEngine.UI.Widgets;

type
  TUIMenu = class;
  TUIMenuBar = class;

  TUIMenuItem = class
  private
    FCaption: SystemString;
    FEnabled: Boolean;
    FChecked: Boolean;
    FSeparator: Boolean;
    FOnClick: TNotifyEvent;
    FMenu: TUIMenu;
    FShortcut: SystemString;
    FSub: TUIMenu;
  public
    constructor Create;
    property Caption: SystemString read FCaption write FCaption;
    property Shortcut: SystemString read FShortcut write FShortcut;
    property Enabled: Boolean read FEnabled write FEnabled;
    property Checked: Boolean read FChecked write FChecked;
    property IsSeparator: Boolean read FSeparator write FSeparator;
    property OnClick: TNotifyEvent read FOnClick write FOnClick;
    { A row that opens a menu of its own.  nil means "a plain command". }
    property Sub: TUIMenu read FSub write FSub;
  end;

  TUIMenu = class(TUIView)
  private
    FItems: TList;
    FSelected: Integer;
    FChild: TUIMenu;
    FOwnerMenu: TUIMenu;
    FOwnerBar: TUIMenuBar;
    FOnClose: TNotifyEvent;
    FMinWidth, FDropWidth, FDropHeight: TDEFloat;
    function GetItem(Index: Integer): TUIMenuItem;
    function GetCount: Integer;
    function RowHeight: TDEFloat;
    function IndexAt(Y: TDEFloat): Integer;
    procedure MoveSelection(Delta: Integer);
    procedure OpenSub(It: TUIMenuItem);
    procedure CloseChild;
    procedure MeasureAndPlace(X, Y: TDEFloat);
    function SeparatorHeight: TDEFloat;
    procedure InvokeSelected;
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean); override;
    procedure DoOutsidePress(X, Y: TDEFloat); override;
  public
    constructor Create; override;
    destructor Destroy; override;
    { Adds a command.  A menu is built top down, one call per line. }
    function AddItem(const ACaption: SystemString; AOnClick: TNotifyEvent): TUIMenuItem;
    { Empties the menu without freeing it: a combo rebuilds its drop on every
      open, and the menu itself is reused. }
    procedure ClearItems;
    function AddSeparator: TUIMenuItem;
    { Adds a row that opens ASub to the right of itself. }
    function AddSubItem(const ACaption: SystemString; ASub: TUIMenu): TUIMenuItem;
    { The rectangle of one row in scene coordinates; a host uses it to place a
      submenu or a test driver to aim at a row. }
    function ItemRect(Index: Integer): TUIRect;
    { Shows the menu with its top left at (X, Y), clamped into the scene, and
      takes the modal stack.  Safe to call on an already open menu. }
    procedure Popup(S: TUIScene; X, Y: TDEFloat);
    procedure Close;
    { TUIScene.Destroy asks every popup on the modal stack to leave before the
      tree goes; the owner still holds the only reference. }
    procedure Dismiss; override;
    property Items[Index: Integer]: TUIMenuItem read GetItem;
    property Count: Integer read GetCount;
    property Selected: Integer read FSelected;
    property OnClose: TNotifyEvent read FOnClose write FOnClose;
    { A floor for the measured width (a combo wants its drop as wide as its own
      face), and hard sizes when the host knows better than the measurement. }
    property MinWidth: TDEFloat read FMinWidth write FMinWidth;
    property DropWidth: TDEFloat read FDropWidth write FDropWidth;
    property DropHeight: TDEFloat read FDropHeight write FDropHeight;
  end;

  { A horizontal strip of titles, each owning a menu.  The host puts it at the
    top of a window's content and lays its own controls below it; the bar keeps
    its own height and draws its own band. A menu opened from here knows its bar,
    so pressing another title switches menus instead of closing them. }
  TUIMenuBar = class(TUIView)
  private
    FTitles: TList;
    FHot: Integer;
    FOpen: Integer;
    function GetCount: Integer;
    function GetMenu(Index: Integer): TUIMenu;
    procedure Layout;
    function BandRect(Index: Integer): TUIRect;
    function IndexAt(X, Y: TDEFloat): Integer;
    procedure MenuClosed(Sender: TObject);
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean); override;
  public
    constructor Create; override;
    destructor Destroy; override;
    { Adds a title and the menu it opens.  The bar does not own the menu: free
      it after the bar, as with any other TUIMenu. }
    function AddMenu(const ACaption: SystemString; AMenu: TUIMenu): TUIMenu;
    procedure OpenIndex(Index: Integer);
    procedure CloseMenu;
    { Moves the open menu Delta titles left or right (wrapping), used by the
      Left/Right keys while a bar menu is up. }
    procedure StepMenu(Current: TUIMenu; Delta: Integer);
    { True when the press landed on a title: the bar then either switches to
      that menu or closes the open one, and the menu must not swallow the press. }
    function PressTitle(X, Y: TDEFloat): Boolean;
    { Where a title sits on screen; a host uses it to aim a hint at the bar. }
    function TitleRect(Index: Integer): TUIRect;
    property Count: Integer read GetCount;
    property Menus[Index: Integer]: TUIMenu read GetMenu;
    { Which menu is open, or -1. }
    property OpenMenuIndex: Integer read FOpen;
  end;

  TUIToolTip = class(TUIView)
  private
    FScene: TUIScene;
    FDelay: Double;
    FHold: Double;
    FShown: Boolean;
    FText: SystemString;
    FSource: TUIView;
    procedure HideTip;
    procedure ShowTip;
  protected
    procedure DoPaint(D: TDrawEngine); override;
  public
    constructor Create; override;
    { Starts watching the scene.  The host calls Tick once per frame with the
      elapsed seconds, right after Scene.Tick. }
    procedure Attach(S: TUIScene);
    procedure Tick(Dt: Double);
    property Delay: Double read FDelay write FDelay;
    property Shown: Boolean read FShown;
    property Text: SystemString read FText;
  end;

implementation

const
  MENU_PAD_X = 14;
  MENU_PAD_Y = 8;
  { Rows come from the theme now; only the hairline separator and the grip
    gutter stay constants, because neither is a line of text. }
  MENU_SEP = 9;
  MENU_GUTTER = 22;
  MENU_MIN_W = 120;
  TIP_PAD_X = 10;
  TIP_PAD_Y = 6;
  TIP_OFFSET = 18;

{ --------------------------------- TUIMenuItem ----------------------------- }

constructor TUIMenuItem.Create;
begin
  inherited Create;
  FEnabled := True;
end;

{ ---------------------------------- TUIMenu -------------------------------- }

constructor TUIMenu.Create;
begin
  inherited Create;
  FItems := TList.Create;
  FSelected := -1;
  { The menu takes the focus while it is up so the arrows and Enter reach it,
    but it never shows a focus ring and Tab must not walk into it. }
  Focusable := True;
  TabStop := False;
  HitTestable := True;
  { A menu that opens a submenu puts it on the modal stack above this one; the
    child must hand presses it does not contain back down, or the parent would
    go deaf as soon as a submenu opened. }
  PassThroughModal := True;
  Name := 'menu';
end;

destructor TUIMenu.Destroy;
var
  I: Integer;
begin
  for I := 0 to FItems.Count - 1 do
      TUIMenuItem(FItems[I]).Free;
  FItems.Free;
  inherited;
end;

function TUIMenu.GetItem(Index: Integer): TUIMenuItem;
begin
  Result := TUIMenuItem(FItems[Index]);
end;

function TUIMenu.GetCount: Integer;
begin
  Result := FItems.Count;
end;

function TUIMenu.RowHeight: TDEFloat;
begin
  { A menu row is a control row: it follows the theme, which in turn follows one
    measured line of glyphs.  The old fixed 30 px was a fourth place to keep in
    step with the font. }
  Result := Theme.RowHeight;
end;

function TUIMenu.SeparatorHeight: TDEFloat;
begin
  Result := MENU_SEP;
end;

procedure TUIMenu.ClearItems;
var
  I: Integer;
begin
  for I := 0 to FItems.Count - 1 do
      TUIMenuItem(FItems[I]).Free;
  FItems.Clear;
  FSelected := -1;
  Repaint;
end;

function TUIMenu.AddItem(const ACaption: SystemString; AOnClick: TNotifyEvent): TUIMenuItem;
begin
  Result := TUIMenuItem.Create;
  Result.FCaption := ACaption;
  Result.FOnClick := AOnClick;
  Result.FMenu := Self;
  FItems.Add(Result);
end;

function TUIMenu.AddSeparator: TUIMenuItem;
begin
  Result := TUIMenuItem.Create;
  Result.FSeparator := True;
  Result.FMenu := Self;
  FItems.Add(Result);
end;

function TUIMenu.AddSubItem(const ACaption: SystemString; ASub: TUIMenu): TUIMenuItem;
begin
  Result := AddItem(ACaption, nil);
  Result.FSub := ASub;
  if ASub <> nil then
      ASub.FOwnerMenu := Self;
end;

procedure TUIMenu.CloseChild;
begin
  if FChild = nil then
      Exit;
  { Close clears FChild through the back pointer, so take a copy first. }
  FChild.Close;
  FChild := nil;
end;

procedure TUIMenu.OpenSub(It: TUIMenuItem);
var
  R: TUIRect;
begin
  if (It = nil) or (It.FSub = nil) or (not It.Enabled) then
    begin
      CloseChild;
      Exit;
    end;
  if FChild = It.FSub then
      Exit;
  CloseChild;
  R := ItemRect(FItems.IndexOf(It));
  { Overlap the parent by a few pixels so the two panels read as one stack,
    and let the child clamp itself into the scene. }
  It.FSub.Popup(Scene, R[1, 0] - 3, R[0, 1] - 5);
  FChild := It.FSub;
end;

function TUIMenu.ItemRect(Index: Integer): TUIRect;
var
  I: Integer;
  Y, H: TDEFloat;
begin
  Y := MENU_PAD_Y;
  for I := 0 to Index - 1 do
    begin
      if GetItem(I).IsSeparator then
          Y := Y + SeparatorHeight
      else
          Y := Y + RowHeight;
    end;
  if GetItem(Index).IsSeparator then
      H := SeparatorHeight
  else
      H := RowHeight;
  Result := UIRectWH(Left + 1, Top + Y, Width - 2, H);
end;

function TUIMenu.IndexAt(Y: TDEFloat): Integer;
var
  I: Integer;
  R: TUIRect;
begin
  Result := -1;
  for I := 0 to Count - 1 do
    begin
      R := ItemRect(I);
      { ItemRect is already in scene coordinates, the pointer event too. }
      if (Y >= R[0, 1]) and (Y < R[1, 1]) then
          Exit(I);
    end;
end;

procedure TUIMenu.MeasureAndPlace(X, Y: TDEFloat);
var
  I: Integer;
  W, H, Best: TDEFloat;
  D: TDrawEngine;
  Th: TUITheme;
begin
  Th := Theme;
  if Scene = nil then
      Exit;
  D := Scene.Measurer;
  Best := MENU_MIN_W;
  if FMinWidth > Best then
      Best := FMinWidth;
  H := MENU_PAD_Y * 2;
  for I := 0 to Count - 1 do
    begin
      if GetItem(I).IsSeparator then
          H := H + SeparatorHeight
      else
        begin
          H := H + RowHeight;
          W := UITextWidth(D, GetItem(I).Caption, Th.FontSize) +
            MENU_GUTTER + MENU_PAD_X * 2;
          if GetItem(I).Shortcut <> '' then
              W := W + UITextWidth(D, GetItem(I).Shortcut, Th.FontSmall) + MENU_PAD_X;
          if W > Best then
              Best := W;
        end;
    end;
  if FDropWidth > 0 then
      Best := FDropWidth;
  if FDropHeight > 0 then
      H := FDropHeight;
  { Keep the menu inside the scene: flip up / left rather than clip. }
  if X + Best > Scene.Width then
      X := Scene.Width - Best;
  if Y + H > Scene.Height then
      Y := Scene.Height - H;
  if X < 0 then
      X := 0;
  if Y < 0 then
      Y := 0;
  Bounds := UIRectWH(X, Y, Best, H);
end;

procedure TUIMenu.Popup(S: TUIScene; X, Y: TDEFloat);
var
  I: Integer;
begin
  if S = nil then
      Exit;
  if Parent <> nil then
      Close;
  FSelected := -1;
  { First enabled row is the default target for the keyboard. }
  for I := 0 to Count - 1 do
      if (not GetItem(I).IsSeparator) and GetItem(I).Enabled then
        begin
          FSelected := I;
          Break;
        end;
  { Join the tree first: the measurement needs a scene for the font metrics. }
  S.Root.Add(Self);
  MeasureAndPlace(X, Y);
  S.PushModal(Self);
  S.SetFocus(Self, frProgram);
  Repaint;
end;

procedure TUIMenu.Close;
var
  S: TUIScene;
begin
  S := Scene;
  if S = nil then
      Exit;
  { A child popup must go first: it sits above this menu on the modal stack. }
  CloseChild;
  if FOwnerMenu <> nil then
      FOwnerMenu.FChild := nil;
  if S.ModalTop = Self then
      S.PopModal;
  { Removing detaches the subtree; from here on Scene is nil and a second Close
    (a combo frees its drop in its destructor) is a no-op. }
  if Parent <> nil then
      Parent.Remove(Self);
  FSelected := -1;
  S.Invalidate;
  if Assigned(FOnClose) then
      FOnClose(Self);
end;

procedure TUIMenu.Dismiss;
begin
  Close;
end;

procedure TUIMenu.MoveSelection(Delta: Integer);
var
  I, N: Integer;
begin
  if Count = 0 then
      Exit;
  I := FSelected;
  if I < 0 then
      I := 0
  else
      I := I + Delta;
  N := 0;
  while (N <= Count) and ((I < 0) or (I >= Count) or GetItem(I).IsSeparator or
    (not GetItem(I).Enabled)) do
    begin
      if I < 0 then
          I := Count - 1
      else if I >= Count then
          I := 0
      else
          I := I + Delta;
      Inc(N);
    end;
  if (I >= 0) and (I < Count) then
    begin
      FSelected := I;
      Repaint;
    end;
end;

procedure TUIMenu.InvokeSelected;
var
  It: TUIMenuItem;
begin
  if (FSelected < 0) or (FSelected >= Count) then
      Exit;
  It := GetItem(FSelected);
  if It.IsSeparator or (not It.Enabled) then
      Exit;
  { Close first: the command may open a dialog or rebuild the scene, and the
    menu must not be left holding the modal stack while it happens. }
  Close;
  if Assigned(It.OnClick) then
      It.OnClick(It);
end;

procedure TUIMenu.DoPaint(D: TDrawEngine);
var
  Th: TUITheme;
  R, TR: TUIRect;
  I: Integer;
  It: TUIMenuItem;
  Ink: TDEColor;
begin
  Th := Theme;
  R := ScreenRect;
  { A soft drop shadow, same idea as the window: two passes, no blur. }
  D.FillBox(UIRectWH(R[0, 0] + 3, R[0, 1] + 3, UIRectWidth(R), UIRectHeight(R)),
    DEColor(0, 0, 0, 0.28));
  D.FillBox(R, Th.PanelBg);
  UIFrame(D, R, Th.PanelStroke, Round(Th.Stroke));
  for I := 0 to Count - 1 do
    begin
      It := GetItem(I);
      TR := ItemRect(I);
      if It.IsSeparator then
        begin
          D.FillBox(UIRectWH(TR[0, 0] + MENU_PAD_X, Round((TR[0, 1] + TR[1, 1]) * 0.5),
            UIRectWidth(TR) - MENU_PAD_X * 2, 1), Th.PanelStroke);
          Continue;
        end;
      if (I = FSelected) and It.Enabled then
          D.FillBox(TR, Th.Accent);
      if not It.Enabled then
          Ink := Th.Muted
      else if I = FSelected then
          Ink := Th.AccentInk
      else
          Ink := Th.Ink;
      if It.Checked then
          UIDrawTextLeft(D, UIRect(TR[0, 0] + MENU_PAD_X - 6, TR[0, 1],
            TR[1, 0], TR[1, 1]), '*', Th.FontSize, Ink);
      UIDrawTextLeft(D, UIRect(TR[0, 0] + MENU_PAD_X + 12, TR[0, 1],
        TR[1, 0] - MENU_PAD_X, TR[1, 1]), It.Caption, Th.FontSize, Ink);
      if It.FSub <> nil then
          UIDrawTextRight(D, UIRect(TR[0, 0], TR[0, 1], TR[1, 0] - MENU_PAD_X - 2,
            TR[1, 1]), '>', Th.FontSize, Ink)
      else if It.Shortcut <> '' then
          UIDrawTextRight(D, UIRect(TR[0, 0], TR[0, 1], TR[1, 0] - MENU_PAD_X,
            TR[1, 1]), It.Shortcut, Th.FontSmall, Ink);
    end;
end;

procedure TUIMenu.DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean);
var
  I: Integer;
begin
  I := IndexAt(P.Y);
  if I <> FSelected then
    begin
      FSelected := I;
      Repaint;
    end;
  { Resting on a row with a submenu opens it - even when that row was already
    the selected one - and resting on a plain row closes whatever was open. }
  if I >= 0 then
      OpenSub(GetItem(I))
  else
      CloseChild;
  Handled := True;
end;

procedure TUIMenu.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
var
  I: Integer;
begin
  Handled := True;
  { Aim from the press itself, not from the last hover.  A mouse moves before it
    clicks, but a finger does not: on a touch screen the first event a row ever
    sees is the press, and the row under the finger has to become the target or
    the pick falls back to whatever the keyboard had selected. }
  I := IndexAt(P.Y);
  if I >= 0 then
      FSelected := I;
end;

procedure TUIMenu.DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean);
begin
  Handled := True;
  InvokeSelected;
end;

procedure TUIMenu.DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean);
begin
  case K.Key of
    UIKey_Up: begin
      MoveSelection(-1);
      Handled := True;
    end;
    UIKey_Down: begin
      MoveSelection(1);
      Handled := True;
    end;
    UIKey_Home: begin
      FSelected := -1;
      MoveSelection(1);
      Handled := True;
    end;
    UIKey_End: begin
      FSelected := Count;
      MoveSelection(-1);
      Handled := True;
    end;
    UIKey_Enter: begin
      InvokeSelected;
      Handled := True;
    end;
    UIKey_Right: begin
      if (FSelected >= 0) and (GetItem(FSelected).FSub <> nil)
        and GetItem(FSelected).Enabled then
        begin
          OpenSub(GetItem(FSelected));
          if FChild <> nil then
              Scene.SetFocus(FChild, frProgram);
        end
      else if FOwnerBar <> nil then
          { A menu opened from a bar: right walks to the next title's menu. }
          FOwnerBar.StepMenu(Self, 1);
      Handled := True;
    end;
    UIKey_Left: begin
      { Back to the parent menu, which takes the focus back as it pops; at the
        top level, walk to the previous title of the bar. }
      if FOwnerMenu <> nil then
          Close
      else if FOwnerBar <> nil then
          FOwnerBar.StepMenu(Self, -1);
      Handled := True;
    end;
    UIKey_Escape: begin
      Close;
      Handled := True;
    end;
  end;
end;

procedure TUIMenu.DoOutsidePress(X, Y: TDEFloat);
var
  Root: TUIMenu;
begin
  { A press on another title of the bar that owns this menu switches menus
    instead of closing them: that is what a menu bar does. }
  if (FOwnerBar <> nil) and FOwnerBar.PressTitle(X, Y) then
      Exit;
  { Otherwise a press outside a stack of menus dismisses the whole stack, like
    a desktop menu, not just the deepest panel. }
  Root := Self;
  while Root.FOwnerMenu <> nil do
      Root := Root.FOwnerMenu;
  Root.Close;
end;

{ --------------------------------- TUIMenuBar ------------------------------ }

type
  TUIBand = class
  public
    Caption: SystemString;
    Menu: TUIMenu;
    X, W: TDEFloat;
  end;

constructor TUIMenuBar.Create;
begin
  inherited Create;
  FTitles := TList.Create;
  FHot := -1;
  FOpen := -1;
  HitTestable := True;
  Name := 'menubar';
  Cursor := ucHand;
end;

destructor TUIMenuBar.Destroy;
var
  I: Integer;
begin
  for I := 0 to FTitles.Count - 1 do
      TUIBand(FTitles[I]).Free;
  FTitles.Free;
  inherited;
end;

function TUIMenuBar.GetCount: Integer;
begin
  Result := FTitles.Count;
end;

function TUIMenuBar.GetMenu(Index: Integer): TUIMenu;
begin
  Result := TUIBand(FTitles[Index]).Menu;
end;

function TUIMenuBar.AddMenu(const ACaption: SystemString; AMenu: TUIMenu): TUIMenu;
var
  B: TUIBand;
begin
  Result := AMenu;
  if AMenu = nil then
      Exit;
  B := TUIBand.Create;
  B.Caption := ACaption;
  B.Menu := AMenu;
  FTitles.Add(B);
  AMenu.FOwnerBar := Self;
  { The bar needs to know when its menu closed by any route: Esc, a command, a
    press outside. }
  AMenu.OnClose := MenuClosed;
  Layout;
  Repaint;
end;

procedure TUIMenuBar.Layout;
var
  I: Integer;
  B: TUIBand;
  D: TDrawEngine;
  X: TDEFloat;
begin
  if FTitles.Count = 0 then
      Exit;
  if Scene <> nil then
      D := Scene.Measurer
  else
      D := nil;
  X := 6;
  for I := 0 to FTitles.Count - 1 do
    begin
      B := TUIBand(FTitles[I]);
      B.X := X;
      if D <> nil then
          B.W := UITextWidth(D, B.Caption, Theme.FontSize) + 22
      else
          B.W := Length(B.Caption) * 9 + 22;
      X := X + B.W;
    end;
end;

function TUIMenuBar.BandRect(Index: Integer): TUIRect;
var
  R: TUIRect;
  B: TUIBand;
begin
  R := ScreenRect;
  B := TUIBand(FTitles[Index]);
  Result := UIRect(R[0, 0] + B.X, R[0, 1], R[0, 0] + B.X + B.W, R[1, 1]);
end;

function TUIMenuBar.IndexAt(X, Y: TDEFloat): Integer;
var
  I: Integer;
  R: TUIRect;
begin
  Result := -1;
  if Scene = nil then
      Exit;
  Layout;
  R := ScreenRect;
  if (Y < R[0, 1]) or (Y >= R[1, 1]) then
      Exit;
  for I := 0 to FTitles.Count - 1 do
      if (X >= BandRect(I)[0, 0]) and (X < BandRect(I)[1, 0]) then
          Exit(I);
end;

procedure TUIMenuBar.DoPaint(D: TDrawEngine);
var
  Th: TUITheme;
  R, BR, TR: TUIRect;
  I: Integer;
  B: TUIBand;
  Bg, Ink: TDEColor;
begin
  Th := Theme;
  R := ScreenRect;
  D.FillBox(R, Th.TitleBarBg);
  Layout;
  for I := 0 to FTitles.Count - 1 do
    begin
      B := TUIBand(FTitles[I]);
      BR := BandRect(I);
      if I = FOpen then
        begin
          Bg := Th.Accent;
          Ink := Th.AccentInk;
        end
      else if I = FHot then
        begin
          Bg := Th.ButtonBgHover;
          Ink := Th.TitleBarInk;
        end
      else
        begin
          Bg := Th.TitleBarBg;
          Ink := Th.TitleBarInk;
        end;
      if (I = FOpen) or (I = FHot) then
          D.FillBox(BR, Bg);
      TR := UIRect(BR[0, 0] + 11, BR[0, 1], BR[1, 0] - 6, BR[1, 1]);
      UIDrawTextLeft(D, TR, UIFitText(D, B.Caption, Th.FontSize, UIRectWidth(TR)),
        Th.FontSize, Ink);
    end;
  { One hairline under the strip, the same idiom the title bar uses. }
  D.FillBox(UIRect(R[0, 0], R[1, 1] - 1, R[1, 0], R[1, 1]), 0, Th.WindowBorder);
end;

procedure TUIMenuBar.DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean);
var
  I: Integer;
begin
  I := IndexAt(P.X, P.Y);
  if I <> FHot then
    begin
      FHot := I;
      Repaint;
    end;
  Handled := True;
end;

procedure TUIMenuBar.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
var
  I: Integer;
begin
  I := IndexAt(P.X, P.Y);
  if I < 0 then
      Exit;
  Handled := True;
  if FOpen = I then
      CloseMenu
  else
      OpenIndex(I);
end;

procedure TUIMenuBar.DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean);
begin
  Handled := True;
end;

procedure TUIMenuBar.MenuClosed(Sender: TObject);
begin
  if (FOpen >= 0) and (FOpen < FTitles.Count) and (TUIBand(FTitles[FOpen]).Menu = Sender) then
    begin
      FOpen := -1;
      Repaint;
    end;
end;

procedure TUIMenuBar.OpenIndex(Index: Integer);
var
  B: TUIBand;
  R: TUIRect;
begin
  if (Index < 0) or (Index >= FTitles.Count) or (Scene = nil) then
      Exit;
  if FOpen = Index then
      Exit;
  if FOpen >= 0 then
      CloseMenu;
  B := TUIBand(FTitles[Index]);
  if B.Menu.Parent <> nil then
      B.Menu.Close;
  R := BandRect(Index);
  Layout;
  B.Menu.Popup(Scene, ScreenRect[0, 0] + B.X, ScreenRect[1, 1]);
  FOpen := Index;
  Repaint;
end;

procedure TUIMenuBar.CloseMenu;
var
  I: Integer;
  M: TUIMenu;
begin
  I := FOpen;
  FOpen := -1;
  if (I >= 0) and (I < FTitles.Count) then
    begin
      M := TUIBand(FTitles[I]).Menu;
      if M.Parent <> nil then
          M.Close;
    end;
  Repaint;
end;

procedure TUIMenuBar.StepMenu(Current: TUIMenu; Delta: Integer);
var
  I, J: Integer;
begin
  I := -1;
  for J := 0 to FTitles.Count - 1 do
      if TUIBand(FTitles[J]).Menu = Current then
        begin
          I := J;
          Break;
        end;
  if I < 0 then
      Exit;
  J := (I + Delta + FTitles.Count) mod FTitles.Count;
  if J <> I then
      OpenIndex(J);
end;

function TUIMenuBar.TitleRect(Index: Integer): TUIRect;
begin
  Layout;
  Result := BandRect(Index);
end;

function TUIMenuBar.PressTitle(X, Y: TDEFloat): Boolean;
var
  I: Integer;
begin
  Result := False;
  if (Scene = nil) or (not UIContains(ScreenRect, X, Y)) then
      Exit;
  I := IndexAt(X, Y);
  if I < 0 then
      Exit;
  Result := True;
  if I = FOpen then
      CloseMenu
  else
      OpenIndex(I);
end;
{ --------------------------------- TUIToolTip ------------------------------ }

constructor TUIToolTip.Create;
begin
  inherited Create;
  FDelay := 0.45;
  FHold := 0;
  FShown := False;
  HitTestable := False;
  Visible := False;
  Name := 'tooltip';
end;

procedure TUIToolTip.Attach(S: TUIScene);
begin
  FScene := S;
end;

procedure TUIToolTip.ShowTip;
begin
  if FShown or (FScene = nil) or (FSource = nil) then
      Exit;
  FShown := True;
  Visible := True;
  if Parent = nil then
      FScene.Root.Add(Self);
  FScene.Invalidate;
end;

procedure TUIToolTip.HideTip;
begin
  if not FShown then
      Exit;
  FShown := False;
  FText := '';
  FSource := nil;
  Visible := False;
  if Parent <> nil then
      Parent.Remove(Self);
  if FScene <> nil then
      FScene.Invalidate;
end;

procedure TUIToolTip.Tick(Dt: Double);
var
  V: TUIView;
  D: TDrawEngine;
  Th: TUITheme;
  R, TR: TUIRect;
  W, H, X, Y: TDEFloat;
begin
  if FScene = nil then
      Exit;
  V := FScene.Hovered;
  { A menu owns the screen while it is up; no tips behind it. }
  if (V <> nil) and (FScene.ModalTop <> nil) then
      V := nil;
  if (V = nil) or (V.Hint = '') then
    begin
      FHold := 0;
      HideTip;
      Exit;
    end;
  if V <> FSource then
    begin
      HideTip;
      FSource := V;
      FText := V.Hint;
      FHold := 0;
    end;
  FHold := FHold + Dt;
  if not FShown then
    begin
      if FHold >= FDelay then
        begin
          Th := Theme;
          D := FScene.Measurer;
          W := UITextWidth(D, FText, Th.FontSmall) + TIP_PAD_X * 2;
          H := UILineHeight(D, Th.FontSmall) + TIP_PAD_Y * 2 + 4;
          R := V.ScreenRect;
          X := R[0, 0];
          Y := R[1, 1] + 4;
          if X + W > FScene.Width then
              X := FScene.Width - W;
          if Y + H > FScene.Height then
              Y := R[0, 1] - H - 4;
          if X < 0 then
              X := 0;
          if Y < 0 then
              Y := 0;
          Bounds := UIRectWH(X, Y, W, H);
          ShowTip;
        end;
    end
  else if FSource <> nil then
    begin
      { Follow the source if it moved (window drag, list scroll). }
      R := FSource.ScreenRect;
      TR := Bounds;
      if (Abs(TR[0, 0] - R[0, 0]) > 0.5) or (Abs(TR[0, 1] - (R[1, 1] + 4)) > 0.5) then
          Bounds := UIRectWH(R[0, 0], R[1, 1] + 4, UIRectWidth(TR), UIRectHeight(TR));
    end;
end;

procedure TUIToolTip.DoPaint(D: TDrawEngine);
var
  Th: TUITheme;
  R: TUIRect;
begin
  Th := Theme;
  R := ScreenRect;
  D.FillBox(UIRectWH(R[0, 0] + 2, R[0, 1] + 2, UIRectWidth(R), UIRectHeight(R)),
    DEColor(0, 0, 0, 0.22));
  D.FillBox(R, Th.TitleBarBg);
  UIFrame(D, R, Th.PanelStroke, 1);
  UIDrawTextCentered(D, R, FText, Th.FontSmall, Th.TitleBarInk);
end;

end.
