unit Z.DrawEngine.UI.App;

{
  The application chrome: the widgets a program window has and a widget
  catalogue does not.

  Why a separate unit
  -------------------
  Core/Widgets/List answer "what is a control".  This unit answers "what does a
  program look like": a tab strip across the top, a status bar that reports counts
  on the right, a section header that names a block of a form, and a toast for
  the one thing every program needs - an answer that does not stop the user.

  Everything here is a TUIView, so it composes with the rest: a status bar docks
  to the bottom of a window, a tab strip to the top, and both follow the theme,
  the font scale and the focus ring without extra code at the page level.

  The look follows the 217-325 Render_Demo family: warm near-black surfaces, an
  all-caps section header in the accent colour, a hairline rule, secondary text
  in muted cream.  A UI page and a canvas page should read as pages of one kit.

  Tab geometry is measured in DoPaint and cached, because text metrics need the
  engine and hit testing happens between paints.  That is also why the first
  paint of a strip is the moment its layout becomes valid: nothing can be clicked
  before it has been drawn.
}

{ Delphi rejects the MODE directive; FPC needs it for Delphi semantics. }
{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine, Z.DrawEngine.UI.Types,
  Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core;

type
  { Asked before a tab moves.  Returning False keeps the current tab, which is
    how an app refuses to leave a form with unsaved edits. }
  TUITabBeforeChange = function(Sender: TObject; NewIndex: Integer): Boolean of object;

  { A horizontal strip of tabs, the primary navigation of an app window. }
  TUITabStrip = class(TUIView)
  private
    FItems: TStringList;
    FTabIndex: Integer;
    FOnChange: TNotifyEvent;
    FHoverIndex: Integer;
    FOnBeforeChange: TUITabBeforeChange;
    FTabX: array of TDEFloat;
    FTabW: array of TDEFloat;
    procedure SetTabIndex(const V: Integer);
    function TabRect(const Index: Integer): TUIRect;
    function TabAt(X, Y: TDEFloat): Integer;
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean); override;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure ItemsChanged;
    procedure NextTab;
    procedure PrevTab;
    property Items: TStringList read FItems;
    property TabIndex: Integer read FTabIndex write SetTabIndex;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    { Asked before a click or an arrow key moves the tab.  Returning False keeps
      the current tab, which is how an app refuses to leave a dirty form. }
    property OnBeforeChange: TUITabBeforeChange read FOnBeforeChange write FOnBeforeChange;
  end;

  { The bar along the bottom of an app window.  One message on the left, one
    readout on the right ("12 items", "0 of 6 selected"), a hairline on top. }
  TUIStatusBar = class(TUIView)
  private
    FText: SystemString;
    FRightText: SystemString;
    procedure SetText(const S: SystemString);
    procedure SetRightText(const S: SystemString);
  protected
    procedure DoPaint(D: TDrawEngine); override;
  public
    property Text: SystemString read FText write SetText;
    property RightText: SystemString read FRightText write SetRightText;
  end;

  { "SCENE PARAMETERS" of the canvas demos, as a widget: an all-caps label in the
    accent colour with a hairline rule running to the right edge.  Groups a form
    into named blocks without drawing a heavy box around each one. }
  TUISection = class(TUIView)
  private
    FCaption: SystemString;
    procedure SetCaption(const S: SystemString);
  protected
    procedure DoPaint(D: TDrawEngine); override;
  public
    property Caption: SystemString read FCaption write SetCaption;
  end;

  { A toast: the answer to "saved", "copied", "no rows matched".  It never takes
    focus and never blocks, and it leaves on its own after Secs. }
  TUIToast = class(TUIView)
  private
    FText: SystemString;
    FLeft: Double;
    FOnDone: TNotifyEvent;
    procedure SetText(const S: SystemString);
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoTick(const Dt: Double); override;
    function HitTestSelf(X, Y: TDEFloat): Boolean; override;
  public
    constructor Create; override;
    { Seconds to live.  Showing again restarts the clock. }
    procedure Show(const AMsg: SystemString; Secs: Double = 2.2);
    function Busy: Boolean;
    procedure Dismiss;
    property Text: SystemString read FText;
    property OnDone: TNotifyEvent read FOnDone write FOnDone;
  end;

implementation

{ -------------------------------- TUITabStrip ----------------------------- }

constructor TUITabStrip.Create;
begin
  inherited Create;
  HitTestable := True;
  Focusable := True;
  TabStop := True;
  Cursor := ucHand;
  FItems := TStringList.Create;
  FTabIndex := 0;
  FHoverIndex := -1;
end;

destructor TUITabStrip.Destroy;
begin
  FreeAndNil(FItems);
  inherited Destroy;
end;

procedure TUITabStrip.ItemsChanged;
begin
  if FTabIndex >= FItems.Count then
      FTabIndex := FItems.Count - 1;
  if FTabIndex < 0 then
      FTabIndex := 0;
  Repaint;
end;

function TUITabStrip.TabRect(const Index: Integer): TUIRect;
var
  R: TUIRect;
begin
  R := ScreenRect;
  if (Index < 0) or (Index >= Length(FTabX)) then
      Exit(UIRectWH(R[0, 0], R[0, 1], 0, UIRectHeight(R)));
  Result := UIRectWH(R[0, 0] + FTabX[Index], R[0, 1], FTabW[Index], UIRectHeight(R));
end;

function TUITabStrip.TabAt(X, Y: TDEFloat): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to Length(FTabX) - 1 do
      if UIContains(TabRect(I), X, Y) then
          Exit(I);
end;

procedure TUITabStrip.SetTabIndex(const V: Integer);
var
  N: Integer;
begin
  N := V;
  if N < 0 then
      N := 0;
  if N > FItems.Count - 1 then
      N := FItems.Count - 1;
  if N = FTabIndex then
      Exit;
  if Assigned(FOnBeforeChange) and (FItems.Count > 0) then
      if not FOnBeforeChange(Self, N) then
          Exit;
  FTabIndex := N;
  Repaint;
  if Assigned(FOnChange) then
      FOnChange(Self);
end;

procedure TUITabStrip.NextTab;
begin
  SetTabIndex(FTabIndex + 1);
end;

procedure TUITabStrip.PrevTab;
begin
  SetTabIndex(FTabIndex - 1);
end;

procedure TUITabStrip.DoPaint(D: TDrawEngine);
var
  R, TR: TUIRect;
  Th: TUITheme;
  I: Integer;
  InkC: TDEColor;
  X, W, Pad: TDEFloat;
begin
  Th := Theme;
  R := ScreenRect;
  D.FillBox(R, Th.PanelBg);
  { The hairline under the strip is the shared edge with the content below. }
  D.FillBox(UIRect(R[0, 0], R[1, 1] - Th.Stroke, R[1, 0], R[1, 1]), Th.PanelStroke);

  { Measure once per paint: each tab is its caption plus two paddings, laid out
    left to right with a small gap.  Cached for the hit test. }
  SetLength(FTabX, FItems.Count);
  SetLength(FTabW, FItems.Count);
  Pad := Th.PadX * 1.6;
  X := Pad;
  for I := 0 to FItems.Count - 1 do
    begin
      W := UITextWidth(D, FItems[I], Th.FontSize) + Pad * 2;
      FTabX[I] := X;
      FTabW[I] := W;
      X := X + W + 4;
    end;

  for I := 0 to FItems.Count - 1 do
    begin
      TR := TabRect(I);
      if I = FHoverIndex then
          D.FillBox(TR, DEColor(Th.Ink[0], Th.Ink[1], Th.Ink[2], 0.05));
      if I = FTabIndex then
        begin
          { Active tab: accent underline plus the page ink.  The underline is the
            only strong mark, so the strip stays quiet next to the content. }
          D.FillBox(UIRect(TR[0, 0], TR[1, 1] - 3, TR[1, 0], TR[1, 1]), Th.Accent);
          InkC := Th.Ink;
        end
      else
          InkC := Th.Muted;
      UIDrawTextCentered(D, TR, UIFitText(D, FItems[I], Th.FontSize,
        UIRectWidth(TR)), Th.FontSize, InkC);
    end;
end;

procedure TUITabStrip.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
var
  I: Integer;
begin
  if not Enabled then
      Exit;
  RequestFocus;
  Handled := True;
  I := TabAt(P.X, P.Y);
  if I >= 0 then
      SetTabIndex(I);
end;

procedure TUITabStrip.DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean);
var
  H: Integer;
begin
  H := TabAt(P.X, P.Y);
  if H <> FHoverIndex then
    begin
      FHoverIndex := H;
      Repaint;
    end;
end;

procedure TUITabStrip.DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean);
begin
  if Enabled then
      Handled := True;
end;

procedure TUITabStrip.DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean);
begin
  if not Enabled then
      Exit;
  case K.Key of
    UIKey_Left:
      begin
        PrevTab;
        Handled := True;
      end;
    UIKey_Right:
      begin
        NextTab;
        Handled := True;
      end;
    UIKey_Home:
      begin
        SetTabIndex(0);
        Handled := True;
      end;
    UIKey_End:
      begin
        SetTabIndex(FItems.Count - 1);
        Handled := True;
      end;
  end;
end;

{ -------------------------------- TUIStatusBar ---------------------------- }

procedure TUIStatusBar.SetText(const S: SystemString);
begin
  if FText = S then
      Exit;
  FText := S;
  Repaint;
end;

procedure TUIStatusBar.SetRightText(const S: SystemString);
begin
  if FRightText = S then
      Exit;
  FRightText := S;
  Repaint;
end;

procedure TUIStatusBar.DoPaint(D: TDrawEngine);
var
  R: TUIRect;
  Th: TUITheme;
  RW: TDEFloat;
begin
  Th := Theme;
  R := ScreenRect;
  D.FillBox(R, Th.PanelBg);
  D.FillBox(UIRect(R[0, 0], R[0, 1], R[1, 0], R[0, 1] + Th.Stroke), Th.PanelStroke);
  RW := 0;
  if FRightText <> '' then
      RW := UITextWidth(D, FRightText, Th.FontSmall) + Th.PadX * 2;
  UIDrawTextLeft(D, UIRect(R[0, 0] + Th.PadX, R[0, 1], R[1, 0] - RW - Th.PadX, R[1, 1]),
    UIFitText(D, FText, Th.FontSmall, Max(8, UIRectWidth(R) - RW - Th.PadX * 2)),
    Th.FontSmall, Th.Muted);
  if FRightText <> '' then
      UIDrawTextRight(D, UIRect(R[1, 0] - RW, R[0, 1], R[1, 0] - Th.PadX, R[1, 1]),
        UIFitText(D, FRightText, Th.FontSmall, RW - Th.PadX * 2),
        Th.FontSmall, Th.Ink);
end;

{ --------------------------------- TUISection ----------------------------- }

procedure TUISection.SetCaption(const S: SystemString);
begin
  if FCaption = S then
      Exit;
  FCaption := S;
  Repaint;
end;

procedure TUISection.DoPaint(D: TDrawEngine);
var
  R: TUIRect;
  Th: TUITheme;
  TW: TDEFloat;
  Y: TDEFloat;
begin
  Th := Theme;
  R := ScreenRect;
  UIDrawTextLeft(D, R, UIFitText(D, FCaption, Th.FontSmall, UIRectWidth(R)),
    Th.FontSmall, Th.Accent);
  TW := UITextWidth(D, FCaption, Th.FontSmall);
  Y := (R[0, 1] + R[1, 1]) * 0.5;
  if TW + Th.PadX < UIRectWidth(R) then
      D.FillBox(UIRect(R[0, 0] + TW + Th.PadX, Y - 0.5, R[1, 0], Y + 0.5),
        Th.PanelStroke);
end;

{ ---------------------------------- TUIToast ------------------------------ }

constructor TUIToast.Create;
begin
  inherited Create;
  HitTestable := False;
  Focusable := False;
  Visible := False;
  FLeft := 0;
end;

procedure TUIToast.SetText(const S: SystemString);
begin
  if FText = S then
      Exit;
  FText := S;
  Repaint;
end;

procedure TUIToast.Show(const AMsg: SystemString; Secs: Double);
begin
  SetText(AMsg);
  FLeft := Secs;
  Visible := True;
  Repaint;
end;

function TUIToast.Busy: Boolean;
begin
  Result := Visible and (FLeft > 0);
end;

procedure TUIToast.Dismiss;
begin
  if not Visible then
      Exit;
  Visible := False;
  FLeft := 0;
  Repaint;
  if Assigned(FOnDone) then
      FOnDone(Self);
end;

procedure TUIToast.DoTick(const Dt: Double);
begin
  if not Busy then
      Exit;
  FLeft := FLeft - Dt;
  if FLeft <= 0 then
      Dismiss
  else
      Repaint;
end;

function TUIToast.HitTestSelf(X, Y: TDEFloat): Boolean;
begin
  { A toast is a report, not a target: clicks go through it to whatever it sits
    over, so a save message never eats the click that follows. }
  Result := False;
end;

procedure TUIToast.DoPaint(D: TDrawEngine);
var
  R: TUIRect;
  Th: TUITheme;
  A: TDEFloat;
begin
  if FText = '' then
      Exit;
  Th := Theme;
  R := ScreenRect;
  { The last 0.35 s fade out instead of popping off the screen. }
  A := Min(1.0, Max(0.0, FLeft / 0.35));
  D.FillBox(R, DEColor(Th.Accent[0] * 0.22, Th.Accent[1] * 0.18, Th.Accent[2] * 0.10,
    0.94 * A));
  UIFrame(D, R, DEColor(Th.Accent[0], Th.Accent[1], Th.Accent[2], 0.85 * A),
    Round(Th.Stroke));
  UIDrawTextCentered(D, UIInflate(R, -Th.PadX),
    UIFitText(D, FText, Th.FontSize, UIRectWidth(R) - Th.PadX * 2), Th.FontSize,
    DEColor(Th.Ink[0], Th.Ink[1], Th.Ink[2], A));
end;

end.
