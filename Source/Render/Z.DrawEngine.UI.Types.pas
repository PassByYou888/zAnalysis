unit Z.DrawEngine.UI.Types;

{
  Shared value types for the Z UI layer.

  The layer deliberately reuses the engine's own value types (TDERect, TDEVec,
  TDEColor, TDEFloat) instead of inventing parallel ones: every widget paints
  through TDrawEngine, so a second rectangle type would only add conversions at
  every call site and a second chance to get the winding wrong.

  Coordinate model
  ----------------
  A view stores Left/Top/Width/Height in its *parent's* coordinate space.
  ScreenRect walks the chain up to the root.  There is no separate layout cache
  yet: the trees are shallow (window > content > widget) and correctness beats a
  cache that can go stale, which is the classic UI bug.

  Units: 1 = 1 pixel of the design canvas, the same unit the engine uses for
  DrawText / FillBox.  No DPI scaling here; the host scales the whole canvas.
}

{ Delphi rejects the MODE directive; FPC needs it for Delphi semantics. }
{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Math,
  Z.Core, Z.DrawEngine;

type
  TUIRect = TDERect;
  TUIPoint = TDEVec;

  { Pointer buttons we route.  The engine's own tap API is left-button only and
    is kept for the legacy TDrawEngine_RectButton path. }
  TUIPointerButton = (pbLeft, pbRight, pbMiddle);

  { What produced a pointer sample.  A widget that behaves differently under a
    finger than under a mouse asks this instead of guessing from the host: a
    list pans on a touch drag but selects on a mouse drag only when the drag
    starts on a row, and a slider wants a wider grab zone on touch. }
  TUIPointerSource = (psMouse, psTouch, psPen);

  { One pointer sample in scene coordinates (pixels, origin at top left). }
  TUIPointerEvent = record
    X, Y: TDEFloat;
    Button: TUIPointerButton;
    Wheel: Integer;
    Shift, Ctrl, Alt: Boolean;
    { psMouse for a desktop host, psTouch for a finger.  A host that has no
      touch hardware simply never sets it, and every widget keeps its mouse
      behaviour. }
    Source: TUIPointerSource;
  end;

  { One key event.  Key carries a Windows virtual-key code so a host adapter
    maps 1:1 and no widget has to know about LCL or FMX enums.  Text input
    arrives separately (see TUIScene.TextInput) because a key press is not a
    character once IME or dead keys are involved. }
  TUIKeyEvent = record
    Key: Word;
    Shift, Ctrl, Alt: Boolean;
  end;

  { Cursor the host should show while the pointer is over the UI.  The scene
    reports it, the host applies it; the widgets never touch a platform cursor. }
  TUICursor = (ucDefault, ucHand, ucText, ucMove, ucResizeH, ucResizeV,
    ucCross, ucWait, ucResizeNWSE);

  { Horizontal alignment for text widgets.  Own enum on purpose: TAlign lives in
    LCL's Controls / FMX's Types, and the UI core must compile without either. }
  TUIAlign = (uaLeft, uaCenter, uaRight);

  { Rank of an action.  A dialog has one primary, a few normal ones and at most
    one destructive one; without the rank every button shouts the same. }
  TUIButtonKind = (ubNormal, ubPrimary, ubDanger, ubGhost);

  { Where an optional leading picture sits relative to the caption.  ipLeft is
    the save/load/refresh bar; ipTop is the toolbar tile that stacks a 24 px
    glyph over a short label.  Horizontal placement keeps the icon and the text
    on one baseline, which is why the two are treated as a single centred group
    instead of an icon glued to the left edge. }
  TUIIconPlacement = (ipLeft, ipTop);

  { Which parent edges a view is tied to.  The set decides what happens when
    the parent is resized - the same model every desktop toolkit uses:

      [akLeft, akTop]        the default: a fixed top-left corner, which is
                             why every pre-anchor host keeps its exact pixels;
      [akLeft, akTop, akRight] the width follows the parent (left edge fixed,
                             width grows by the same delta as the parent);
      [akRight, akTop]       the view keeps its distance to the right edge;
      all four               the view stretches with the parent.

    A set that names neither akLeft nor akRight keeps the *horizontal centre*
    ratio, which is what a centred button in a dialog wants. }
  TUIAnchor = (akLeft, akTop, akRight, akBottom);
  TUIAnchors = set of TUIAnchor;

  { Docking inside the parent's client rectangle.  ualNone keeps the explicit
    rectangle (plus anchors); the others claim a strip of the parent, in child
    order, and ualClient takes what is left.  This is the one layout pass the
    layer owns - a page says "bar on top, status at the bottom, list fills the
    rest" instead of recomputing four rectangles on every resize. }
  TUIAlignMode = (ualNone, ualTop, ualBottom, ualLeft, ualRight, ualClient);

  { Space kept between a docked view and the parent edge. }
  TUIMargins = record
    Left, Top, Right, Bottom: TDEFloat;
  end;

  { Why focus moved.  Widgets use it to decide whether to select all (pointer)
    or just place the caret (tab), which is what users expect from a field. }
  TUIFocusReason = (frProgram, frPointer, frTab, frShiftTab);

const
  { Classic fixed corner: the value every existing demo page already has. }
  UIAnchorsTopLeft: TUIAnchors = [akLeft, akTop];
  { Full stretch in both axes. }
  UIAnchorsAll: TUIAnchors = [akLeft, akTop, akRight, akBottom];
  { Horizontal stretch, fixed top: a toolbar row or a status line. }
  UIAnchorsTop: TUIAnchors = [akLeft, akTop, akRight];
  { Vertical stretch, fixed left: a side bar. }
  UIAnchorsLeft: TUIAnchors = [akLeft, akTop, akBottom];

function UIMargins(L, T, R, B: TDEFloat): TUIMargins;

const
  { Virtual-key codes used by the widgets.  Only the ones the P0 widget set
    reacts to; a host passes through anything else and it is ignored. }
  UIKey_Back = 8;
  UIKey_Tab = 9;
  UIKey_Enter = 13;
  UIKey_Escape = 27;
  UIKey_Space = 32;
  UIKey_End = 35;
  UIKey_Home = 36;
  UIKey_Left = 37;
  UIKey_Up = 38;
  UIKey_Right = 39;
  UIKey_Down = 40;
  UIKey_Delete = 46;

  { Default caret blink half period, seconds.  Matches the platform feel
    (530 ms on / 530 ms off) without asking the host for a timer. }
  UI_CARET_BLINK = 0.53;

  { The single character ellipsis, U+2026, in utf8.  Defined once for the whole
    layer: a fit routine, a field and a menu must all cut with the same mark or
    a page reads as if it used two different conventions. }
  UI_ELLIPSIS = #$E2#$80#$A6;

{ ------------------------------- rectangles ------------------------------- }

function UIRect(L, T, R, B: TDEFloat): TUIRect;
function UIRectWH(L, T, W, H: TDEFloat): TUIRect;
function UIRectSize(const R: TUIRect): TUIPoint;
function UIRectWidth(const R: TUIRect): TDEFloat;
function UIRectHeight(const R: TUIRect): TDEFloat;
function UIRectCentre(const R: TUIRect): TUIPoint;
function UIInflate(const R: TUIRect; D: TDEFloat): TUIRect;
function UIOffset(const R: TUIRect; DX, DY: TDEFloat): TUIRect;
function UIContains(const R: TUIRect; X, Y: TDEFloat): Boolean;
function UIIntersects(const A, B: TUIRect): Boolean;
function UIIntersectRect(const A, B: TUIRect): TUIRect;
function UIRectEmpty(const R: TUIRect): Boolean;

{ --------------------------- utf8 caret helpers --------------------------- }

{ Byte index (1 based, as Pascal strings are) of the next / previous utf8
  sequence start, clamped to [1, Length(S) + 1].  A caret inside a multi byte
  sequence would let backspace cut a character in half, so every move goes
  through these. }
function UIUtf8Next(const S: SystemString; Index: Integer): Integer;
function UIUtf8Prev(const S: SystemString; Index: Integer): Integer;
function UIUtf8Count(const S: SystemString): Integer;

{ Process wide clipboard.  The UI layer must not touch the OS clipboard: that
  needs a window handle and a message pump, and the same code has to run in a
  console probe and in an FMX host.  A host that wants the system clipboard
  subscribes by writing/reading these two, so every widget behaves identically
  on every platform. }
function UIClipboardGet: SystemString;
procedure UIClipboardSet(const S: SystemString);

{ ------------------------------ text backend ---------------------------- }

{ Optional text backend for the whole layer.  When a host assigns one, every
  string the widgets paint - label, button, field, list row, menu, caption,
  ellipsis measurement - is measured and rasterised through it instead of the
  engine's baked glyph atlas.

  Why this exists: the engine's atlas is a Latin subset keyed by code unit, so
  CJK cannot be drawn through it at all, and its glyph edges differ between the
  GL and software backends.  A host on Windows can hand the layer a GDI text
  backend: real hinting, real font fallback, CJK included, one rasteriser for
  both backends.

  Contract: Measure returns the advance width, the ink height and how far the
  ink starts below the drawing origin.  Draw paints S so that its ink box top
  lands at (X, Y) - the same meaning UIDrawText* gives the engine path.  Both
  are in design pixels, the unit of TUITheme.FontSize. }
type
  IUITextRenderer = interface
    ['{6E2A6B31-9C4F-4F0E-9A18-2C5C0B7A1D01}']
    function Measure(const S: SystemString; Size: TDEFloat;
      out W, InkH, InkTop: TDEFloat): Boolean;
    function Draw(D: TDrawEngine; const S: SystemString; Size: TDEFloat;
      X, Y: TDEFloat; Color: TDEColor): Boolean;
  end;

var
  { nil means "engine atlas", which is what every released host gets. }
  UITextRenderer: IUITextRenderer = nil;
implementation

function UIRect(L, T, R, B: TDEFloat): TUIRect;
begin
  Result[0, 0] := L;
  Result[0, 1] := T;
  Result[1, 0] := R;
  Result[1, 1] := B;
end;

function UIMargins(L, T, R, B: TDEFloat): TUIMargins;
begin
  Result.Left := L;
  Result.Top := T;
  Result.Right := R;
  Result.Bottom := B;
end;

function UIRectWH(L, T, W, H: TDEFloat): TUIRect;
begin
  Result := UIRect(L, T, L + W, T + H);
end;

function UIRectSize(const R: TUIRect): TUIPoint;
begin
  Result[0] := R[1, 0] - R[0, 0];
  Result[1] := R[1, 1] - R[0, 1];
end;

function UIRectWidth(const R: TUIRect): TDEFloat;
begin
  Result := R[1, 0] - R[0, 0];
end;

function UIRectHeight(const R: TUIRect): TDEFloat;
begin
  Result := R[1, 1] - R[0, 1];
end;

function UIRectCentre(const R: TUIRect): TUIPoint;
begin
  Result[0] := (R[0, 0] + R[1, 0]) * 0.5;
  Result[1] := (R[0, 1] + R[1, 1]) * 0.5;
end;

function UIInflate(const R: TUIRect; D: TDEFloat): TUIRect;
begin
  Result := UIRect(R[0, 0] - D, R[0, 1] - D, R[1, 0] + D, R[1, 1] + D);
end;

function UIOffset(const R: TUIRect; DX, DY: TDEFloat): TUIRect;
begin
  Result := UIRect(R[0, 0] + DX, R[0, 1] + DY, R[1, 0] + DX, R[1, 1] + DY);
end;

function UIContains(const R: TUIRect; X, Y: TDEFloat): Boolean;
begin
  Result := (X >= R[0, 0]) and (X < R[1, 0]) and (Y >= R[0, 1]) and (Y < R[1, 1]);
end;

function UIIntersects(const A, B: TUIRect): Boolean;
begin
  Result := (A[0, 0] < B[1, 0]) and (B[0, 0] < A[1, 0]) and
    (A[0, 1] < B[1, 1]) and (B[0, 1] < A[1, 1]);
end;

function UIIntersectRect(const A, B: TUIRect): TUIRect;
begin
  Result := UIRect(Max(A[0, 0], B[0, 0]), Max(A[0, 1], B[0, 1]),
    Min(A[1, 0], B[1, 0]), Min(A[1, 1], B[1, 1]));
end;

function UIRectEmpty(const R: TUIRect): Boolean;
begin
  Result := (R[1, 0] <= R[0, 0]) or (R[1, 1] <= R[0, 1]);
end;

function UIUtf8Next(const S: SystemString; Index: Integer): Integer;
begin
  Result := Index;
  if (Result < 1) or (Result > Length(S)) then
    begin
      if Result < 1 then
          Result := 1;
      Exit;
    end;
  Inc(Result);
  { Skip the continuation bytes (10xxxxxx) of the sequence that starts at the
    old position, so the next call lands on a real character boundary. }
  while (Result <= Length(S)) and ((Byte(S[Result]) and $C0) = $80) do
      Inc(Result);
end;

function UIUtf8Prev(const S: SystemString; Index: Integer): Integer;
begin
  Result := Index;
  if Result > Length(S) + 1 then
      Result := Length(S) + 1;
  if Result <= 1 then
    begin
      Result := 1;
      Exit;
    end;
  Dec(Result);
  while (Result > 1) and ((Byte(S[Result]) and $C0) = $80) do
      Dec(Result);
end;

function UIUtf8Count(const S: SystemString): Integer;
var
  I: Integer;
begin
  Result := 0;
  I := 1;
  while I <= Length(S) do
    begin
      Inc(Result);
      I := UIUtf8Next(S, I);
    end;
end;

var
  UIClipboardBuffer: SystemString = '';

function UIClipboardGet: SystemString;
begin
  Result := UIClipboardBuffer;
end;

procedure UIClipboardSet(const S: SystemString);
begin
  UIClipboardBuffer := S;
end;

end.
