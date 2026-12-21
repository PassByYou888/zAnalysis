unit Z.DrawEngine.UI.Widgets;

{
  The P0 widget set: button, checkbox and single line text field.

  All three follow the same rules:
    * paint only through TDrawEngine, using theme tokens for every colour;
    * never read the platform (no LCL, no FMX, no GDI): text metrics come from
      the engine's ink API, which is the crisp sampling path settled in README
      section 54 of the render demo suite;
    * report a cursor, never set one;
    * keep the focus ring inside their own rectangle so a widget can be laid out
      flush against a window edge without the ring being cut off.

  TUIEdit is deliberately text-only in P0: caret, insertion, deletion and
  horizontal scroll.  Selection and clipboard are phase P3 and are listed as
  missing in README.md rather than half implemented here.
}

{ Delphi rejects the MODE directive; FPC needs it for Delphi semantics. }
{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core;

type
  TUIButton = class(TUIView)
  private
    FCaption: SystemString;
    FOnClick: TNotifyEvent;
    FIsDefault: Boolean;
    FKind: TUIButtonKind;
    { Optional leading picture.  Borrowed unless the host asked the button to
      take ownership, which is the only way a shared icon cache stays shared. }
    FIcon: TMRaster;
    FOwnsIcon: Boolean;
    FIconSize: TDEFloat;
    FIconPlacement: TUIIconPlacement;
    FIconGap: TDEFloat;
    procedure SetKind(const V: TUIButtonKind);
    procedure SetIcon(AIcon: TMRaster; AOwns: Boolean);
    procedure ReleaseIcon;
    { Icon + caption painted as one centred group.  Split out because the same
      run has to serve both placements and both fit the inner rectangle. }
    procedure PaintContent(D: TDrawEngine; const Inner: TUIRect; Th: TUITheme;
      const InkC: TDEColor);
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean); override;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure Click;
    property Caption: SystemString read FCaption write FCaption;
    property OnClick: TNotifyEvent read FOnClick write FOnClick;
    { Enter activates a default button even when it does not hold the focus. }
    property IsDefault: Boolean read FIsDefault write FIsDefault;
    { Visual rank, the thing every real dialog needs: one primary action, the
      rest secondary, and a destructive one that must not look like the others.
      Colour only - metrics stay put, so a page never reflows when a rank
      changes mid-session (a delete button that becomes primary, say). }
    property Kind: TUIButtonKind read FKind write SetKind;
    { Takes ownership of AIcon.  Pass nil to drop the icon; the caption then
      recentres on its own, which is why the icon never reserves space when it
      is absent. }
    procedure AdoptIcon(AIcon: TMRaster);
    { Borrowed icon: the caller keeps ownership and must outlive the button. }
    procedure BorrowIcon(AIcon: TMRaster);
    { Loads a file into an owned raster.  Returns False (and keeps the previous
      icon) when the file is missing or not decodable, so a theme's icon set can
      be probed without try/except in the host. }
    function LoadIcon(const AFileName: SystemString): Boolean;
    { 0 = derive from the button height (about 1.6 x the body font). }
    property IconSize: TDEFloat read FIconSize write FIconSize;
    property IconPlacement: TUIIconPlacement read FIconPlacement write FIconPlacement;
    { 0 = theme IconGap. }
    property IconGap: TDEFloat read FIconGap write FIconGap;
  end;

  TUIToggle = class(TUIView)
  private
    FCaption: SystemString;
    FChecked: Boolean;
    FOnChange: TNotifyEvent;
    procedure SetChecked(const V: Boolean);
    procedure Toggle;
    { The indicator square in screen space.  DoPaint and the focus ring both ask
      this one function, so a ring and a box can never drift apart. }
    function BoxRect: TUIRect;
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean); override;
    { Ring the box, not the whole row: an inset ring on the row used to paint
      over the tick and the caption's first glyph. }
    function FocusRingRect: TUIRect; override;
  public
    constructor Create; override;
    property Caption: SystemString read FCaption write FCaption;
    property Checked: Boolean read FChecked write SetChecked;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

  TUIEdit = class(TUIView)
  private
    FText: SystemString;
    FPlaceholder: SystemString;
    FCaret: Integer;
    FMaxChars: Integer;
    FPassword: Boolean;
    FOnChange: TNotifyEvent;
    FScrollX: TDEFloat;
    FReadOnly: Boolean;
    { Selection anchor, byte index on a utf8 boundary.  -1 means "no selection";
      the selection is the half open range between anchor and caret. }
    FSelAnchor: Integer;
    procedure SetText(const V: SystemString);
    procedure SetCaretPos(const V: Integer);
    procedure SetPassword(const V: Boolean);
    function DisplayText: SystemString;
    procedure ClearSelection;
    function SelectionLo: Integer;
    function SelectionHi: Integer;
    function HasSelection: Boolean;
    procedure MoveCaretTo(V: Integer; KeepSelection: Boolean);
    procedure SelectAll;
    procedure DeleteSelection;
    procedure CopySelection(const Cut: Boolean);
    procedure PasteClipboard;
    function CaretAt(const X: TDEFloat): Integer;
    function PrefixWidth(D: TDrawEngine; const S: SystemString; ByteIndex: Integer;
      Size: TDEFloat): TDEFloat;
    procedure DoChanged;
    procedure InsertText(const S: SystemString);
    procedure DeleteRange(FromIdx, ToIdx: Integer);
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean); override;
    procedure DoTextInput(const S: SystemString; var Handled: Boolean); override;
    procedure DoGotFocus(const Reason: TUIFocusReason); override;
    { AutoSize on a one line field means "take a row height"; the width the host
      gave stays, because a field's width is a layout decision, not content. }
    procedure DoAutoSize; override;
  public
    constructor Create; override;
    property Text: SystemString read FText write SetText;
    property Placeholder: SystemString read FPlaceholder write FPlaceholder;
    { Byte index into Text, 1..Length(Text)+1, always on a utf8 boundary. }
    property CaretPos: Integer read FCaret write SetCaretPos;
    property SelStart: Integer read SelectionLo;
    property SelEnd: Integer read SelectionHi;
    property Selected: Boolean read HasSelection;
    property MaxChars: Integer read FMaxChars write FMaxChars;
    property Password: Boolean read FPassword write SetPassword;
    property ReadOnly: Boolean read FReadOnly write FReadOnly;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    { Where the insertion point sits right now, in scene coordinates, for a host
      that has to park an IME candidate window under it.  False when the field
      does not hold the focus: the host then leaves the IME window alone.  The
      rectangle is the caret bar the painter draws, not the whole field, because
      a candidate list belongs under the text being composed. }
    function CaretScreenRect(out R: TUIRect): Boolean;
  end;

  { --- P2: value controls and grouped choices ----------------------------- }

  TUIRadioGroup = class;

  { One choice of a radio group.  A radio never owns its exclusivity rule: it
    asks the nearest TUIRadioGroup ancestor to check it, and the group unchecks
    its siblings.  That keeps the rule in one place and lets a radio be placed
    anywhere under the group (inside a sub panel, next to a label). }
  TUIRadio = class(TUIView)
  private
    FCaption: SystemString;
    FChecked: Boolean;
    FOnChange: TNotifyEvent;
    { Set while a sibling is being unchecked by the group: the change is a
      consequence, not a user action, so it must stay silent. }
    FSilent: Boolean;
    function GetGroup: TUIRadioGroup;
    procedure SetChecked(const V: Boolean);
    procedure ForceUncheck;
    procedure NotifyChange;
    { The indicator circle in screen space; shared by painting and the ring. }
    function BoxRect: TUIRect;
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean); override;
    function FocusRingRect: TUIRect; override;
  public
    constructor Create; override;
    property Caption: SystemString read FCaption write FCaption;
    property Checked: Boolean read FChecked write SetChecked;
    property Group: TUIRadioGroup read GetGroup;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

  { Vertical stack of radios with one selection.  ItemIndex = -1 means "nothing
    chosen", which is a legitimate state a dialog may start in. }
  TUIRadioGroup = class(TUIPanel)
  private
    FItems: TList;
    FItemIndex: Integer;
    FOnChange: TNotifyEvent;
    function GetItem(Index: Integer): TUIRadio;
    function GetItemCount: Integer;
    procedure SetItemIndex(const V: Integer);
    procedure LayoutItems;
  protected
    procedure DoBoundsChanged; override;
    { AutoSize: the group asks for exactly its stack of rows. }
    procedure DoAutoSize; override;
  public
    constructor Create; override;
    destructor Destroy; override;
    function AddItem(const ACaption: SystemString): TUIRadio;
    function ItemAt(const ACaption: SystemString): TUIRadio;
    { Called by a radio that was just checked.  Unchecks every sibling. }
    procedure NotifyItemCheck(AItem: TUIRadio);
    property Items[Index: Integer]: TUIRadio read GetItem;
    property ItemCount: Integer read GetItemCount;
    property ItemIndex: Integer read FItemIndex write SetItemIndex;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

  { Deterministic progress readout.  The bar is two filled rectangles, so the
    two backends cannot disagree about its edge; the numeric readout is optional
    because inside a toolbar a bare bar is what users expect. }
  TUIProgress = class(TUIView)
  private
    FValue: TDEFloat;
    FShowText: Boolean;
    procedure SetValue(const V: TDEFloat);
  protected
    procedure DoPaint(D: TDrawEngine); override;
  public
    constructor Create; override;
    property Value: TDEFloat read FValue write SetValue;
    property ShowText: Boolean read FShowText write FShowText;
  end;

  { Continuous value control.  Drag is captured by the scene (mouse down grabs
    the pointer until up), so a fast drag that leaves the track still tracks the
    pointer, and pressing outside the thumb snaps to the click, which is what
    every desktop slider does. }
  TUISlider = class(TUIView)
  private
    FMin, FMax, FValue, FStep: TDEFloat;
    FOnChange: TNotifyEvent;
    procedure SetValue(const V: TDEFloat);
    procedure SetMin(const V: TDEFloat);
    procedure SetMax(const V: TDEFloat);
    function TrackRect: TUIRect;
    function ThumbRect: TUIRect;
    function ValueAt(const X: TDEFloat): TDEFloat;
    procedure Nudge(const Delta: TDEFloat);
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean); override;
  public
    constructor Create; override;
    property Min: TDEFloat read FMin write SetMin;
    property Max: TDEFloat read FMax write SetMax;
    property Value: TDEFloat read FValue write SetValue;
    property Step: TDEFloat read FStep write FStep;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

  { Titled frame.  The caption sits in a gap cut out of the top edge, which is
    the one visual detail that tells a user "everything inside belongs to this
    group".  Content goes into ContentOffset so the frame never overlaps it. }
  TUIGroupBox = class(TUIPanel)
  private
    FCaption: SystemString;
    FContentPad: TDEFloat;
    FCard: Boolean;
  protected
    procedure DoPaint(D: TDrawEngine); override;
  public
    constructor Create; override;
    property Caption: SystemString read FCaption write FCaption;
    property ContentPad: TDEFloat read FContentPad write FContentPad;
    { Fill the frame with the theme's panel colour instead of letting whatever
      is behind it through. Needed once a window shows a photograph: a caption
      over bare scenery is unreadable, a caption on a card is not. }
    property Card: Boolean read FCard write FCard;
    function ContentRect: TUIRect;
  end;

implementation

{ --------------------------------- TUIButton ------------------------------ }

constructor TUIButton.Create;
begin
  inherited Create;
  HitTestable := True;
  Focusable := True;
  TabStop := True;
  Cursor := ucHand;
  FCaption := 'Button';
  FKind := ubNormal;
  FIconSize := 0;
  FIconGap := 0;
  FIconPlacement := ipLeft;
end;

destructor TUIButton.Destroy;
begin
  ReleaseIcon;
  inherited Destroy;
end;

procedure TUIButton.ReleaseIcon;
begin
  if FOwnsIcon then
      FreeAndNil(FIcon)
  else
      FIcon := nil;
  FOwnsIcon := False;
end;

procedure TUIButton.SetIcon(AIcon: TMRaster; AOwns: Boolean);
begin
  if (AIcon = FIcon) and (AOwns = FOwnsIcon) then
      Exit;
  ReleaseIcon;
  FIcon := AIcon;
  FOwnsIcon := AOwns;
  Repaint;
end;

procedure TUIButton.AdoptIcon(AIcon: TMRaster);
begin
  SetIcon(AIcon, True);
end;

procedure TUIButton.BorrowIcon(AIcon: TMRaster);
begin
  SetIcon(AIcon, False);
end;

function TUIButton.LoadIcon(const AFileName: SystemString): Boolean;
var
  R: TMRaster;
begin
  Result := False;
  if AFileName = '' then
    begin
      SetIcon(nil, False);
      Exit;
    end;
  R := TMRaster.Create;
  try
    R.LoadFromFile(AFileName);
  except
    { A missing or undecodable file is a content problem, not a crash: the
      button keeps its previous icon and the host can log the path. }
    FreeAndNil(R);
  end;
  if R = nil then
      Exit;
  SetIcon(R, True);
  Result := True;
end;

procedure TUIButton.SetKind(const V: TUIButtonKind);
begin
  if FKind = V then
      Exit;
  FKind := V;
  Repaint;
end;

procedure TUIButton.Click;
begin
  if Assigned(FOnClick) then
      FOnClick(Self);
end;

procedure TUIButton.DoPaint(D: TDrawEngine);
var
  R, Inner: TUIRect;
  Th: TUITheme;
  Bg: TDEColor;
  InkC: TDEColor;
begin
  Th := Theme;
  R := ScreenRect;
  case FKind of
    ubPrimary:
      begin
        if not Enabled then
            Bg := DEColor(Th.Accent[0], Th.Accent[1], Th.Accent[2], 0.5)
        else if IsPressed then
            Bg := DEColor(Th.Accent[0] * 0.82, Th.Accent[1] * 0.82, Th.Accent[2] * 0.82, 1)
        else if IsHover then
            Bg := DEColor(Min(1, Th.Accent[0] * 1.08), Min(1, Th.Accent[1] * 1.08),
              Min(1, Th.Accent[2] * 1.05), 1)
        else
            Bg := Th.Accent;
      end;
    ubDanger:
      begin
        if not Enabled then
            Bg := DEColor(Th.Danger[0], Th.Danger[1], Th.Danger[2], 0.45)
        else if IsPressed then
            Bg := DEColor(Th.Danger[0] * 0.80, Th.Danger[1] * 0.80, Th.Danger[2] * 0.80, 1)
        else if IsHover then
            Bg := DEColor(Min(1, Th.Danger[0] * 1.08), Min(1, Th.Danger[1] * 1.10),
              Min(1, Th.Danger[2] * 1.08), 1)
        else
            Bg := Th.Danger;
      end;
    ubGhost:
      begin
        if IsPressed then
            Bg := DEColor(Th.Ink[0], Th.Ink[1], Th.Ink[2], 0.16)
        else if IsHover then
            Bg := DEColor(Th.Ink[0], Th.Ink[1], Th.Ink[2], 0.09)
        else
            Bg := DEColor(Th.Ink[0], Th.Ink[1], Th.Ink[2], 0.0);
      end;
  else
    if not Enabled then
        Bg := Th.ButtonBg
    else if IsPressed then
        Bg := Th.ButtonBgPress
    else if IsHover then
        Bg := Th.ButtonBgHover
    else
        Bg := Th.ButtonBg;
  end;
  D.FillBox(R, Bg);
  if FKind <> ubGhost then
      UIFrame(D, R, Th.ButtonStroke, Round(Th.Stroke));
  if not Enabled then
      InkC := Th.Muted
  else case FKind of
    ubPrimary: InkC := Th.AccentInk;
    ubDanger: InkC := DEColor(1, 0.98, 0.96, 1);
    ubGhost: InkC := Th.Ink;
  else
    InkC := Th.ButtonInk;
  end;
  Inner := UIRect(R[0, 0] + Th.PadX, R[0, 1], R[1, 0] - Th.PadX, R[1, 1]);
  PaintContent(D, Inner, Th, InkC);
  { Ring last, and outside the button edge when the parent has room: an inset
    ring used to run straight through a primary button's stroke and, on a two
    line tile, through the icon. }
  PaintFocusRing(D);
end;

procedure TUIButton.PaintContent(D: TDrawEngine; const Inner: TUIRect;
  Th: TUITheme; const InkC: TDEColor);
var
  MR: TMRaster;
  Gap, Sz, IconW, IconH, TextW, CapLineH: TDEFloat;
  TotalW, TotalH, X, Y: TDEFloat;
  IconR, TextR, GroupR: TUIRect;
  Cap: SystemString;
begin
  MR := FIcon;
  if MR = nil then
    begin
      UIDrawTextCentered(D, Inner, UIFitText(D, FCaption, Th.FontSize,
        UIRectWidth(Inner)), Th.FontSize, InkC);
      Exit;
    end;

  Gap := FIconGap;
  if Gap <= 0 then
      Gap := Th.IconGap;

  { The icon box is a square of IconSize; the picture keeps its own aspect
    inside it, so a wide logo is not squashed into a square glyph. }
  Sz := FIconSize;
  if Sz <= 0 then
      Sz := Min(UIRectHeight(Inner), Th.FontSize * 1.6);
  if Sz <= 0 then
      Sz := 16;
  IconW := Sz;
  IconH := Sz;
  if MR.Width > 0 then
    begin
      if MR.Width >= MR.Height then
          IconH := Sz * MR.Height / MR.Width
      else
          IconW := Sz * MR.Width / Max(1, MR.Height);
    end;

  Cap := UIFitText(D, FCaption, Th.FontSize, UIRectWidth(Inner));
  TextW := 0;
  if Cap <> '' then
      TextW := UITextWidth(D, Cap, Th.FontSize);
  CapLineH := UILineHeight(D, Th.FontSize);

  if FIconPlacement = ipTop then
    begin
      TotalW := Max(IconW, TextW);
      TotalH := IconH + Gap + CapLineH;
    end
  else
    begin
      TotalW := IconW + Gap + TextW;
      TotalH := Max(IconH, CapLineH);
    end;

  X := Inner[0, 0] + Max(0, (UIRectWidth(Inner) - TotalW) * 0.5);
  Y := Inner[0, 1] + Max(0, (UIRectHeight(Inner) - TotalH) * 0.5);
  GroupR := UIRectWH(X, Y, TotalW, TotalH);

  if FIconPlacement = ipTop then
    begin
      IconR := UIRectWH(GroupR[0, 0] + (TotalW - IconW) * 0.5, GroupR[0, 1], IconW, IconH);
      TextR := UIRect(GroupR[0, 0], GroupR[0, 1] + IconH + Gap, GroupR[1, 0],
        GroupR[1, 1]);
    end
  else
    begin
      IconR := UIRectWH(GroupR[0, 0], GroupR[0, 1] + (TotalH - IconH) * 0.5, IconW, IconH);
      TextR := UIRect(GroupR[0, 0] + IconW + Gap, GroupR[0, 1], GroupR[1, 0],
        GroupR[1, 1]);
    end;

  D.DrawPicture(MR, RectV2(0, 0, MR.Width, MR.Height),
    RectV2(IconR[0, 0], IconR[0, 1], IconR[1, 0], IconR[1, 1]), 1);
  { Text is left aligned inside the group cell that follows the icon, and the
    group as a whole is centred: that keeps the optical gap between glyph and
    caption constant for one line and for two. }
  if Cap <> '' then
      UIDrawTextLeft(D, TextR, Cap, Th.FontSize, InkC);
end;

procedure TUIButton.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
begin
  if not Enabled then
      Exit;
  RequestFocus;
  Handled := True;
  Repaint;
end;

procedure TUIButton.DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean);
var
  R: TUIRect;
begin
  if not Enabled then
      Exit;
  Handled := True;
  R := ScreenRect;
  { Release inside counts as a click; dragging off cancels it, like every
    desktop toolkit. }
  if UIContains(R, P.X, P.Y) then
      Click;
  Repaint;
end;

procedure TUIButton.DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean);
begin
  if (K.Key = UIKey_Enter) or (K.Key = UIKey_Space) then
    begin
      Click;
      Handled := True;
    end;
end;

{ --------------------------------- TUIToggle ------------------------------ }

constructor TUIToggle.Create;
begin
  inherited Create;
  HitTestable := True;
  Focusable := True;
  TabStop := True;
  Cursor := ucHand;
  FCaption := 'Toggle';
  FChecked := False;
end;

procedure TUIToggle.SetChecked(const V: Boolean);
begin
  if FChecked = V then
      Exit;
  FChecked := V;
  Repaint;
  if Assigned(FOnChange) then
      FOnChange(Self);
end;

procedure TUIToggle.Toggle;
begin
  SetChecked(not FChecked);
end;

function TUIToggle.BoxRect: TUIRect;
var
  R: TUIRect;
  Th: TUITheme;
begin
  Th := Theme;
  R := ScreenRect;
  Result := UIRectWH(R[0, 0], R[0, 1] + (UIRectHeight(R) - Th.ToggleBox) * 0.5,
    Th.ToggleBox, Th.ToggleBox);
end;

function TUIToggle.FocusRingRect: TUIRect;
begin
  Result := BoxRect;
end;

procedure TUIToggle.DoPaint(D: TDrawEngine);
var
  R, Box, TextR: TUIRect;
  Th: TUITheme;
  Mark: TDEColor;
begin
  Th := Theme;
  R := ScreenRect;
  Box := BoxRect;
  if FChecked then
      D.FillBox(Box, Th.ToggleOn)
  else
      D.FillBox(Box, Th.ToggleOff);
  { The frame is the only thing that shows an unchecked box, so it takes the
    text colour instead of ButtonStroke - at 16 px the darker stroke vanished
    into the panel and the box looked like a hole. }
  UIFrame(D, Box, Th.Muted, Round(Th.Stroke));
  if FChecked then
    begin
      if Enabled then
          Mark := Th.ToggleMark
      else
          Mark := Th.Muted;
      { A check mark drawn as two strokes: no glyph lookup, so it renders the
        same in both backends and at every DPI. }
      D.DrawLine(Vec2(Box[0, 0] + Th.ToggleBox * 0.24, Box[0, 1] + Th.ToggleBox * 0.54),
        Vec2(Box[0, 0] + Th.ToggleBox * 0.43, Box[0, 1] + Th.ToggleBox * 0.73), Mark, 2);
      D.DrawLine(Vec2(Box[0, 0] + Th.ToggleBox * 0.43, Box[0, 1] + Th.ToggleBox * 0.73),
        Vec2(Box[0, 0] + Th.ToggleBox * 0.78, Box[0, 1] + Th.ToggleBox * 0.26), Mark, 2);
    end;
  TextR := UIRect(Box[1, 0] + Th.Gap, R[0, 1], R[1, 0], R[1, 1]);
  UIDrawTextLeft(D, TextR, UIFitText(D, FCaption, Th.FontSize, UIRectWidth(TextR)),
    Th.FontSize, Th.Ink);
  PaintFocusRing(D);
end;

procedure TUIToggle.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
begin
  if not Enabled then
      Exit;
  RequestFocus;
  Handled := True;
end;

procedure TUIToggle.DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean);
var
  R: TUIRect;
begin
  if not Enabled then
      Exit;
  Handled := True;
  R := ScreenRect;
  if UIContains(R, P.X, P.Y) then
      Toggle;
end;

procedure TUIToggle.DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean);
begin
  if K.Key = UIKey_Space then
    begin
      Toggle;
      Handled := True;
    end;
end;

{ ---------------------------------- TUIEdit ------------------------------- }

constructor TUIEdit.Create;
begin
  inherited Create;
  HitTestable := True;
  Focusable := True;
  TabStop := True;
  Cursor := ucText;
  FText := '';
  FPlaceholder := '';
  FCaret := 1;
  FMaxChars := 256;
  FPassword := False;
  FReadOnly := False;
  FScrollX := 0;
end;

procedure TUIEdit.SetText(const V: SystemString);
begin
  if FText = V then
      Exit;
  FText := V;
  if FCaret > Length(FText) + 1 then
      FCaret := Length(FText) + 1;
  if FCaret < 1 then
      FCaret := 1;
  Repaint;
  if Assigned(FOnChange) then
      FOnChange(Self);
end;

procedure TUIEdit.SetCaretPos(const V: Integer);
var
  NewCaret: Integer;
  S: SystemString;
begin
  S := FText;
  NewCaret := V;
  if NewCaret < 1 then
      NewCaret := 1;
  if NewCaret > Length(S) + 1 then
      NewCaret := Length(S) + 1;
  { Snap to a character boundary: a caret inside a utf8 sequence would let the
    next backspace cut a character in half. }
  while (NewCaret > 1) and (NewCaret <= Length(S)) and
    ((Byte(S[NewCaret]) and $C0) = $80) do
      Dec(NewCaret);
  if FCaret = NewCaret then
      Exit;
  FCaret := NewCaret;
  Repaint;
end;

procedure TUIEdit.SetPassword(const V: Boolean);
begin
  if FPassword = V then
      Exit;
  FPassword := V;
  Repaint;
end;

{ ------------------------------ selection -------------------------------- }

procedure TUIEdit.ClearSelection;
begin
  if FSelAnchor >= 0 then
    begin
      FSelAnchor := -1;
      Repaint;
    end;
end;

function TUIEdit.SelectionLo: Integer;
begin
  if FSelAnchor < 0 then
      Exit(FCaret);
  if FSelAnchor < FCaret then
      Result := FSelAnchor
  else
      Result := FCaret;
end;

function TUIEdit.SelectionHi: Integer;
begin
  if FSelAnchor < 0 then
      Exit(FCaret);
  if FSelAnchor > FCaret then
      Result := FSelAnchor
  else
      Result := FCaret;
end;

function TUIEdit.HasSelection: Boolean;
begin
  Result := (FSelAnchor >= 0) and (FSelAnchor <> FCaret);
end;

procedure TUIEdit.MoveCaretTo(V: Integer; KeepSelection: Boolean);
begin
  if KeepSelection then
    begin
      if FSelAnchor < 0 then
          FSelAnchor := FCaret;
    end
  else
      FSelAnchor := -1;
  SetCaretPos(V);
  { A shift move that lands back on the anchor collapses the selection. }
  if (FSelAnchor >= 0) and (FSelAnchor = FCaret) then
      FSelAnchor := -1;
  Repaint;
end;

procedure TUIEdit.SelectAll;
begin
  if FText = '' then
      Exit;
  { Caret and anchor are 1 based byte offsets, so "select all" spans 1 .. len+1. }
  FSelAnchor := 1;
  FCaret := Length(FText) + 1;
  Repaint;
end;

procedure TUIEdit.DeleteSelection;
begin
  if HasSelection then
      DeleteRange(SelectionLo, SelectionHi);
  FSelAnchor := -1;
end;

procedure TUIEdit.CopySelection(const Cut: Boolean);
begin
  { No selection copies the whole field, which is what every text control does
    and what makes Ctrl+C useful in a one-line field. }
  if HasSelection then
      UIClipboardSet(Copy(FText, SelectionLo, SelectionHi - SelectionLo))
  else
      UIClipboardSet(FText);
  if Cut and (not FReadOnly) then
      DeleteSelection;
end;

procedure TUIEdit.PasteClipboard;
var
  S: SystemString;
begin
  if FReadOnly then
      Exit;
  S := UIClipboardGet;
  if S = '' then
      Exit;
  if HasSelection then
      DeleteSelection;
  InsertText(S);
end;

function TUIEdit.DisplayText: SystemString;
var
  I: Integer;
begin
  if not FPassword then
      Exit(FText);
  Result := '';
  for I := 1 to UIUtf8Count(FText) do
      Result := Result + '*';
end;

function TUIEdit.PrefixWidth(D: TDrawEngine; const S: SystemString; ByteIndex: Integer;
  Size: TDEFloat): TDEFloat;
var
  Part: SystemString;
begin
  if ByteIndex <= 1 then
      Exit(0);
  if ByteIndex > Length(S) + 1 then
      ByteIndex := Length(S) + 1;
  Part := Copy(S, 1, ByteIndex - 1);
  Result := UITextWidth(D, Part, Size);
end;

procedure TUIEdit.DoChanged;
begin
  Repaint;
  if Assigned(FOnChange) then
      FOnChange(Self);
end;

procedure TUIEdit.InsertText(const S: SystemString);
var
  Head, Tail: SystemString;
begin
  if FReadOnly or (S = '') then
      Exit;
  if (FMaxChars > 0) and (UIUtf8Count(FText) + UIUtf8Count(S) > FMaxChars) then
      Exit;
  Head := Copy(FText, 1, FCaret - 1);
  Tail := Copy(FText, FCaret, Length(FText));
  FText := Head + S + Tail;
  FCaret := FCaret + Length(S);
  FSelAnchor := -1;
  DoChanged;
end;

procedure TUIEdit.DeleteRange(FromIdx, ToIdx: Integer);
var
  Head, Tail: SystemString;
begin
  if FReadOnly then
      Exit;
  if (FromIdx < 1) or (ToIdx <= FromIdx) then
      Exit;
  Head := Copy(FText, 1, FromIdx - 1);
  Tail := Copy(FText, ToIdx, Length(FText));
  FText := Head + Tail;
  FCaret := FromIdx;
  FSelAnchor := -1;
  DoChanged;
end;

procedure TUIEdit.DoGotFocus(const Reason: TUIFocusReason);
begin
  inherited DoGotFocus(Reason);
  { A click puts the caret under the pointer; a tab leaves it at the end so
    typing continues the text instead of splitting it. }
  if (Reason = frTab) or (Reason = frShiftTab) then
      FCaret := Length(FText) + 1;
end;

procedure TUIEdit.DoPaint(D: TDrawEngine);
var
  R, TextArea, Patch: TUIRect;
  Th: TUITheme;
  Sz: TDEFloat;
  Show: SystemString;
  CaretX, TextW, PadX, FullW, DotW: TDEFloat;
  SelL, SelR: TDEFloat;
  Stroke: TDEColor;
  Empty, TailHidden: Boolean;
begin
  Th := Theme;
  R := ScreenRect;
  Sz := Th.FontSize;
  PadX := 10;
  D.FillBox(R, Th.FieldBg);
  if Focused then
      Stroke := Th.FieldStrokeFocus
  else
      Stroke := Th.FieldStroke;
  UIFrame(D, R, Stroke, Round(Th.Stroke));
  TextArea := UIRect(R[0, 0] + PadX, R[0, 1], R[1, 0] - PadX, R[1, 1]);

  Show := DisplayText;
  Empty := Show = '';

  { Keep the caret inside the field: shift the text left just enough.  The
    measure is taken on the visible string so password masking stays aligned. }
  CaretX := PrefixWidth(D, Show, FCaret, Sz);
  TextW := UIRectWidth(TextArea);
  if CaretX - FScrollX > TextW then
      FScrollX := CaretX - TextW
  else if CaretX - FScrollX < 0 then
      FScrollX := CaretX;
  if FScrollX < 0 then
      FScrollX := 0;

  FullW := UITextWidth(D, Show, Sz);
  { A hidden tail means the caret is not at the end: the part to the right of
    the visible window is not drawn, and a field that silently stops mid glyph
    reads as a broken control.  A single ellipsis says "there is more". }
  TailHidden := (not Empty) and (FullW > TextW) and
    (CaretX - FScrollX <= TextW - 0.5);

  { Everything that belongs to the text is cut to the field: the old code drew
    the whole string shifted, so a long caption left the box and painted over
    the neighbour control.  Both backends cut a picture exactly, and host text
    is a picture. }
  D.PushClip(TextArea);
  try
    if HasSelection and (not Empty) then
      begin
        { Selection behind the glyphs.  Alpha keeps the text readable instead
          of punching a solid block through it. }
        SelL := TextArea[0, 0] + PrefixWidth(D, Show, SelectionLo, Sz) - FScrollX;
        SelR := TextArea[0, 0] + PrefixWidth(D, Show, SelectionHi, Sz) - FScrollX;
        if SelL < TextArea[0, 0] then
            SelL := TextArea[0, 0];
        if SelR > TextArea[1, 0] then
            SelR := TextArea[1, 0];
        if SelR > SelL then
            D.FillBox(UIRectWH(SelL, TextArea[0, 1] + 4, SelR - SelL,
              UIRectHeight(TextArea) - 8),
              DEColor(Th.Accent[0], Th.Accent[1], Th.Accent[2], 0.30));
      end;

    if Empty then
      begin
        if (FPlaceholder <> '') and (not Focused) then
            UIDrawTextLeft(D, TextArea, UIFitText(D, FPlaceholder, Th.FontSmall,
              TextW), Th.FontSmall, Th.Muted);
      end
    else
      UIDrawTextLeft(D, UIOffset(TextArea, -FScrollX, 0), Show, Sz, Th.Ink);

    if TailHidden then
      begin
        DotW := UITextWidth(D, UI_ELLIPSIS, Sz);
        { A solid patch under the dots, so they do not sit on top of a half
          clipped glyph.  It stops at the caret, which is always left of it
          while the tail is hidden. }
        Patch := UIRectWH(TextArea[1, 0] - DotW - 2, TextArea[0, 1] + 3,
          DotW + 2, UIRectHeight(TextArea) - 6);
        D.FillBox(Patch, Th.FieldBg);
        UIDrawTextRight(D, TextArea, UI_ELLIPSIS, Sz, Th.Muted);
      end;

    if Focused and Scene.CaretOn then
      begin
        CaretX := TextArea[0, 0] + PrefixWidth(D, Show, FCaret, Sz) - FScrollX;
        if CaretX < TextArea[0, 0] then
            CaretX := TextArea[0, 0];
        if CaretX > TextArea[1, 0] - Th.CaretWidth then
            CaretX := TextArea[1, 0] - Th.CaretWidth;
        D.FillBox(UIRectWH(CaretX, TextArea[0, 1] + 6, Th.CaretWidth,
          UIRectHeight(TextArea) - 12), Th.Caret);
      end;
  finally
    D.PopClip;
  end;
end;

procedure TUIEdit.DoAutoSize;
begin
  Bounds := UIRectWH(Left, Top, Width, Theme.RowHeight);
end;

function TUIEdit.CaretScreenRect(out R: TUIRect): Boolean;
var
  Area, SR: TUIRect;
  Th: TUITheme;
  D: TDrawEngine;
  Sz, PadX, CaretX, TextW: TDEFloat;
  Show: SystemString;
begin
  R := UIRectWH(0, 0, 0, 0);
  Result := False;
  if (Scene = nil) or (not Focused) then
      Exit;
  D := Scene.Measurer;
  if D = nil then
      Exit;
  Th := Theme;
  Sz := Th.FontSize;
  { Same field the painter uses: the border padding is where the text starts. }
  PadX := 10;
  SR := ScreenRect;
  Area := UIRect(SR[0, 0] + PadX, SR[0, 1], SR[1, 0] - PadX, SR[1, 1]);
  TextW := UIRectWidth(Area);
  if TextW <= Th.CaretWidth then
      Exit;
  { The measure is taken on the visible string, so a password field reports the
    caret where the mask puts it. }
  Show := DisplayText;
  CaretX := PrefixWidth(D, Show, FCaret, Sz) - FScrollX;
  { Clamp without touching FScrollX: a query must not move the painter's state,
    and the caret the person sees is inside the field either way. }
  if CaretX < 0 then
      CaretX := 0;
  if CaretX > TextW - Th.CaretWidth then
      CaretX := TextW - Th.CaretWidth;
  R := UIRectWH(Area[0, 0] + CaretX, Area[0, 1] + 6, Th.CaretWidth,
    UIRectHeight(Area) - 12);
  Result := True;
end;

function TUIEdit.CaretAt(const X: TDEFloat): Integer;
var
  R, TextArea: TUIRect;
  D: TDrawEngine;
  Show: SystemString;
  I, Best, Step: Integer;
  BestDist, Dst, PadX: TDEFloat;
begin
  Result := FCaret;
  D := Scene.Measurer;
  if D = nil then
      Exit;
  { Nearest character boundary to X.  Measuring every prefix is exact for a
    proportional font; a field holds tens of characters, so the cost is
    irrelevant and the caret always lands where the glyph is. }
  R := ScreenRect;
  PadX := 10;
  TextArea := UIRect(R[0, 0] + PadX, R[0, 1], R[1, 0] - PadX, R[1, 1]);
  Show := DisplayText;
  Best := 1;
  BestDist := 1.0E9;
  I := 1;
  repeat
    Dst := Abs(TextArea[0, 0] + PrefixWidth(D, Show, I, Theme.FontSize) - FScrollX - X);
    if Dst < BestDist then
      begin
        BestDist := Dst;
        Best := I;
      end;
    Step := UIUtf8Next(Show, I);
    if Step <= I then
        Break;
    I := Step;
  until I > Length(Show) + 1;
  Result := Best;
end;

procedure TUIEdit.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
var
  R: TUIRect;
begin
  if not Enabled then
      Exit;
  RequestFocus;
  Handled := True;
  R := ScreenRect;
  if not UIContains(R, P.X, P.Y) then
      Exit;
  { Click starts a fresh selection anchor; shift-click extends the old one. }
  if P.Shift then
    begin
      if FSelAnchor < 0 then
          FSelAnchor := FCaret;
    end
  else
      FSelAnchor := -1;
  SetCaretPos(CaretAt(P.X));
  if (FSelAnchor >= 0) and (FSelAnchor = FCaret) then
      FSelAnchor := -1;
end;

procedure TUIEdit.DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean);
begin
  if not Enabled then
      Exit;
  { Drag to select.  IsPressed is the scene's own button state, so the field
    never subscribes to mouse state itself. }
  if not IsPressed then
      Exit;
  if FSelAnchor < 0 then
      FSelAnchor := FCaret;
  SetCaretPos(CaretAt(P.X));
  Handled := True;
end;

procedure TUIEdit.DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean);
begin
  if FReadOnly then
    begin
      { Copy still works in a read only field; editing does not. }
      if K.Ctrl and (K.Key = 67) then
        begin
          CopySelection(False);
          Handled := True;
        end;
      Exit;
    end;
  if K.Ctrl then
    begin
      case K.Key of
        65: { A }
          begin
            SelectAll;
            Handled := True;
          end;
        67: { C }
          begin
            CopySelection(False);
            Handled := True;
          end;
        88: { X }
          begin
            CopySelection(True);
            Handled := True;
          end;
        86: { V }
          begin
            PasteClipboard;
            Handled := True;
          end;
      end;
      if Handled then
          Exit;
    end;
  case K.Key of
    UIKey_Left:
      begin
        MoveCaretTo(UIUtf8Prev(FText, FCaret), K.Shift);
        Handled := True;
      end;
    UIKey_Right:
      begin
        MoveCaretTo(UIUtf8Next(FText, FCaret), K.Shift);
        Handled := True;
      end;
    UIKey_Home:
      begin
        MoveCaretTo(1, K.Shift);
        Handled := True;
      end;
    UIKey_End:
      begin
        MoveCaretTo(Length(FText) + 1, K.Shift);
        Handled := True;
      end;
    UIKey_Back:
      begin
        if HasSelection then
          begin
            DeleteSelection;
            Handled := True;
          end
        else if FCaret > 1 then
          begin
            FSelAnchor := -1;
            DeleteRange(UIUtf8Prev(FText, FCaret), FCaret);
            Handled := True;
          end;
      end;
    UIKey_Delete:
      begin
        if HasSelection then
          begin
            DeleteSelection;
            Handled := True;
          end
        else if FCaret <= Length(FText) then
          begin
            FSelAnchor := -1;
            DeleteRange(FCaret, UIUtf8Next(FText, FCaret));
            Handled := True;
          end;
      end;
  end;
end;

procedure TUIEdit.DoTextInput(const S: SystemString; var Handled: Boolean);
begin
  if FReadOnly then
      Exit;
  { Typing over a selection replaces it, like every other text control. }
  if HasSelection then
      DeleteSelection;
  InsertText(S);
  Handled := True;
end;
{ --------------------------------- TUIRadio ------------------------------- }

constructor TUIRadio.Create;
begin
  inherited Create;
  HitTestable := True;
  Focusable := True;
  TabStop := True;
  Cursor := ucHand;
  FCaption := 'Option';
  FChecked := False;
  FSilent := False;
end;

function TUIRadio.GetGroup: TUIRadioGroup;
var
  V: TUIView;
begin
  Result := nil;
  V := Parent;
  while V <> nil do
    begin
      if V is TUIRadioGroup then
          Exit(TUIRadioGroup(V));
      V := V.Parent;
    end;
end;

procedure TUIRadio.ForceUncheck;
begin
  if not FChecked then
      Exit;
  FSilent := True;
  FChecked := False;
  FSilent := False;
  Repaint;
end;

procedure TUIRadio.NotifyChange;
begin
  if Assigned(FOnChange) then
      FOnChange(Self);
end;

procedure TUIRadio.SetChecked(const V: Boolean);
var
  G: TUIRadioGroup;
begin
  if FChecked = V then
      Exit;
  { Checking goes through the group so the previous choice is dropped; the
    group calls back with the final state. }
  if V and (not FSilent) then
    begin
      G := GetGroup;
      if G <> nil then
        begin
          G.NotifyItemCheck(Self);
          Exit;
        end;
    end;
  FChecked := V;
  Repaint;
  if not FSilent then
      NotifyChange;
end;

{ The ring goes round the box, not round the whole caption: on a radio row the
  caption may run past the frame edge, and a ring that followed it would look like
  a selection rectangle. }
function TUIRadio.FocusRingRect: TUIRect;
begin
  Result := BoxRect;
end;

{ The indicator circle in screen space.  One place computes it, so the painting,
  the hit area and the focus ring cannot drift apart when the theme's box size
  changes. }
function TUIRadio.BoxRect: TUIRect;
var
  R: TUIRect;
  Th: TUITheme;
  Sz: TDEFloat;
begin
  R := ScreenRect;
  Th := Theme;
  Sz := Th.ToggleBox;
  Result := UIRectWH(R[0, 0], R[0, 1] + (UIRectHeight(R) - Sz) * 0.5, Sz, Sz);
end;

procedure TUIRadio.DoPaint(D: TDrawEngine);
var
  R, Box, Hole, Dot, TextR: TUIRect;
  Th: TUITheme;
  Ring, DotC: TDEColor;
  Sz: TDEFloat;
begin
  Th := Theme;
  R := ScreenRect;
  Box := BoxRect;
  Sz := UIRectWidth(Box);
  if FChecked then
      Ring := Th.Accent
  else if Enabled then
      { Unchecked must read as a ring, not as a smudge: ButtonStroke is only a
        shade above the panel and at 16 px the 2 px ring disappeared, which made
        it look as if the box had been painted over by its own caption. }
      Ring := Th.Muted
  else
      Ring := Th.Muted;
  { Ring as two filled ellipses (outer colour, inner hole) rather than a stroked
    circle: DrawEllipse goes through the line path, which the two backends
    antialias differently, while fills match. }
  D.FillEllipse(Box, Ring);
  Hole := UIInflate(Box, -Max(3, Round(Th.Stroke) + 2));
  D.FillEllipse(Hole, Th.FieldBg);
  if FChecked then
    begin
      if Enabled then
          DotC := Th.Accent
      else
          DotC := Th.Muted;
      Dot := UIInflate(Box, -Sz * 0.34);
      D.FillEllipse(Dot, DotC);
    end;
  TextR := UIRect(Box[1, 0] + Th.Gap, R[0, 1], R[1, 0], R[1, 1]);
  if Enabled then
      UIDrawTextLeft(D, TextR, UIFitText(D, FCaption, Th.FontSize, UIRectWidth(TextR)),
        Th.FontSize, Th.Ink)
  else
      UIDrawTextLeft(D, TextR, UIFitText(D, FCaption, Th.FontSize, UIRectWidth(TextR)),
        Th.FontSize, Th.Muted);
  if Focused then
      UIFrame(D, UIInflate(R, -1.5), Th.FocusRing, 2);
end;

procedure TUIRadio.DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean);
var
  R: TUIRect;
begin
  if not Enabled then
      Exit;
  Handled := True;
  R := ScreenRect;
  { Clicking the chosen option again must not toggle it off: a radio group
    always has exactly one item, unlike a checkbox. }
  if UIContains(R, P.X, P.Y) and (not FChecked) then
      Checked := True;
end;

procedure TUIRadio.DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean);
begin
  if (K.Key = UIKey_Space) or (K.Key = UIKey_Enter) then
    begin
      if not FChecked then
          Checked := True;
      Handled := True;
    end;
end;

{ ------------------------------ TUIRadioGroup ----------------------------- }

constructor TUIRadioGroup.Create;
begin
  inherited Create;
  FItems := TList.Create;
  FItemIndex := -1;
  Padding := 0;
end;

destructor TUIRadioGroup.Destroy;
begin
  FreeAndNil(FItems);
  inherited Destroy;
end;

function TUIRadioGroup.GetItem(Index: Integer): TUIRadio;
begin
  Result := TUIRadio(FItems[Index]);
end;

function TUIRadioGroup.GetItemCount: Integer;
begin
  Result := FItems.Count;
end;

procedure TUIRadioGroup.LayoutItems;
var
  I: Integer;
  R: TUIRadio;
  Th: TUITheme;
  Y, Pad, W: TDEFloat;
begin
  Th := Theme;
  { The rows used to start on the group frame itself, so the ring sat on the
    border and the frame looked as if it were covering the value.  One inset
    keeps the frame around the ring and the caption instead of through them. }
  Pad := Th.PadX - 6;
  if Pad < 4 then
      Pad := 4;
  Y := 0;
  for I := 0 to FItems.Count - 1 do
    begin
      R := TUIRadio(FItems[I]);
      { Explicit vertical stack: P2 keeps layout in the caller's hands, and the
        group only guarantees the stack never overlaps. }
      W := Width - Pad * 2;
      if W < 8 then
          W := 8;
      R.Bounds := UIRectWH(Pad, Y, W, Th.RowHeight);
      Y := Y + Th.RowHeight;
    end;
end;

procedure TUIRadioGroup.DoBoundsChanged;
begin
  inherited DoBoundsChanged;
  LayoutItems;
end;

procedure TUIRadioGroup.DoAutoSize;
begin
  Bounds := UIRectWH(Left, Top, Width, FItems.Count * Theme.RowHeight);
end;

function TUIRadioGroup.AddItem(const ACaption: SystemString): TUIRadio;
begin
  Result := TUIRadio.Create;
  Result.Caption := ACaption;
  Add(Result);
  FItems.Add(Result);
  LayoutItems;
  { An AutoSize group grows with every option, so a page never has to count
    rows by hand and then forget to update the number. }
  if AutoSize then
      AutoSizeSelf;
end;

function TUIRadioGroup.ItemAt(const ACaption: SystemString): TUIRadio;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to FItems.Count - 1 do
      if TUIRadio(FItems[I]).Caption = ACaption then
          Exit(TUIRadio(FItems[I]));
end;

procedure TUIRadioGroup.NotifyItemCheck(AItem: TUIRadio);
var
  I, Idx: Integer;
begin
  Idx := FItems.IndexOf(AItem);
  if Idx < 0 then
      Exit;
  for I := 0 to FItems.Count - 1 do
      if FItems[I] <> AItem then
          TUIRadio(FItems[I]).ForceUncheck;
  if not AItem.FChecked then
    begin
      AItem.FChecked := True;
      AItem.Repaint;
    end;
  FItemIndex := Idx;
  AItem.NotifyChange;
  if Assigned(FOnChange) then
      FOnChange(Self);
end;

procedure TUIRadioGroup.SetItemIndex(const V: Integer);
begin
  if (V < -1) or (V >= FItems.Count) then
      Exit;
  if V = FItemIndex then
      Exit;
  if V < 0 then
    begin
      if (FItemIndex >= 0) and (FItemIndex < FItems.Count) then
          TUIRadio(FItems[FItemIndex]).ForceUncheck;
      FItemIndex := -1;
      Exit;
    end;
  NotifyItemCheck(TUIRadio(FItems[V]));
end;

{ ------------------------------- TUIProgress ------------------------------ }

constructor TUIProgress.Create;
begin
  inherited Create;
  HitTestable := False;
  FValue := 0;
  FShowText := True;
end;

procedure TUIProgress.SetValue(const V: TDEFloat);
var
  N: TDEFloat;
begin
  N := V;
  if N < 0 then
      N := 0;
  if N > 100 then
      N := 100;
  if N = FValue then
      Exit;
  FValue := N;
  Repaint;
end;

procedure TUIProgress.DoPaint(D: TDrawEngine);
var
  R, Track, Fill: TUIRect;
  Th: TUITheme;
  BarW, H, Top, W: TDEFloat;
  Txt: SystemString;
begin
  Th := Theme;
  R := ScreenRect;
  H := Th.TrackHeight;
  Top := R[0, 1] + (UIRectHeight(R) - H) * 0.5;
  BarW := UIRectWidth(R);
  if FShowText then
    begin
      Txt := Format('%.0f%%', [FValue]);
      BarW := BarW - UITextWidth(D, '100%', Th.FontSmall) - Th.Gap;
    end;
  Track := UIRectWH(R[0, 0], Top, BarW, H);
  D.FillBox(Track, Th.TrackBg);
  W := BarW * FValue / 100;
  if W > 0 then
    begin
      Fill := UIRectWH(Track[0, 0], Top, W, H);
      D.FillBox(Fill, Th.TrackFill);
    end;
  { No frame around the groove: a 1 px border on both sides of an 8 px bar is
    a third of the ink budget and reads as a double line in GL. }
  if FShowText then
    begin
      Track := UIRect(R[0, 0] + BarW + Th.Gap, R[0, 1], R[1, 0], R[1, 1]);
      UIDrawTextRight(D, Track, Txt, Th.FontSmall, Th.Ink);
    end;
end;

{ -------------------------------- TUISlider ------------------------------- }

constructor TUISlider.Create;
begin
  inherited Create;
  HitTestable := True;
  Focusable := True;
  TabStop := True;
  Cursor := ucHand;
  FMin := 0;
  FMax := 100;
  FValue := 0;
  FStep := 1;
end;

procedure TUISlider.SetMin(const V: TDEFloat);
begin
  if FMin = V then
      Exit;
  FMin := V;
  if FMax < FMin then
      FMax := FMin;
  SetValue(FValue);
  Repaint;
end;

procedure TUISlider.SetMax(const V: TDEFloat);
begin
  if FMax = V then
      Exit;
  FMax := V;
  if FMax < FMin then
      FMax := FMin;
  SetValue(FValue);
  Repaint;
end;

procedure TUISlider.SetValue(const V: TDEFloat);
var
  N: TDEFloat;
begin
  N := V;
  if N < FMin then
      N := FMin;
  if N > FMax then
      N := FMax;
  if FStep > 0 then
      N := FMin + Round((N - FMin) / FStep) * FStep;
  if N > FMax then
      N := FMax;
  if N < FMin then
      N := FMin;
  if N = FValue then
      Exit;
  FValue := N;
  Repaint;
  if Assigned(FOnChange) then
      FOnChange(Self);
end;

function TUISlider.TrackRect: TUIRect;
var
  R: TUIRect;
  Th: TUITheme;
  H, Top: TDEFloat;
begin
  Th := Theme;
  R := ScreenRect;
  H := Th.TrackHeight;
  Top := R[0, 1] + (UIRectHeight(R) - H) * 0.5;
  Result := UIRect(R[0, 0] + Th.ThumbWidth * 0.5, Top,
    R[1, 0] - Th.ThumbWidth * 0.5, Top + H);
end;

function TUISlider.ThumbRect: TUIRect;
var
  T: TUIRect;
  Th: TUITheme;
  Cx: TDEFloat;
begin
  Th := Theme;
  T := TrackRect;
  if FMax > FMin then
      Cx := T[0, 0] + (T[1, 0] - T[0, 0]) * ((FValue - FMin) / (FMax - FMin))
  else
      Cx := T[0, 0];
  Result := UIRectWH(Cx - Th.ThumbWidth * 0.5, T[0, 1] + (UIRectHeight(T) - Th.ThumbHeight) * 0.5,
    Th.ThumbWidth, Th.ThumbHeight);
end;

function TUISlider.ValueAt(const X: TDEFloat): TDEFloat;
var
  T: TUIRect;
  T0: TDEFloat;
begin
  T := TrackRect;
  if UIRectWidth(T) <= 0 then
      Exit(FMin);
  T0 := (X - T[0, 0]) / UIRectWidth(T);
  if T0 < 0 then
      T0 := 0;
  if T0 > 1 then
      T0 := 1;
  Result := FMin + (FMax - FMin) * T0;
end;

procedure TUISlider.Nudge(const Delta: TDEFloat);
begin
  if FStep > 0 then
      SetValue(FValue + Delta * FStep)
  else
      SetValue(FValue + Delta);
end;

procedure TUISlider.DoPaint(D: TDrawEngine);
var
  T, Fill, Thumb, R: TUIRect;
  Th: TUITheme;
  Cx: TDEFloat;
begin
  Th := Theme;
  R := ScreenRect;
  T := TrackRect;
  D.FillBox(T, Th.TrackBg);
  Thumb := ThumbRect;
  Cx := Thumb[0, 0] + UIRectWidth(Thumb) * 0.5;
  if Cx > T[0, 0] then
    begin
      Fill := UIRect(T[0, 0], T[0, 1], Cx, T[1, 1]);
      D.FillBox(Fill, Th.TrackFill);
    end;
  if IsPressed then
      D.FillBox(Thumb, Th.ThumbBgPress)
  else
      D.FillBox(Thumb, Th.ThumbBg);
  UIFrame(D, Thumb, Th.ThumbStroke, 1);
  if Focused then
      UIFrame(D, UIInflate(R, -1.5), Th.FocusRing, 2);
end;

procedure TUISlider.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
var
  R: TUIRect;
begin
  if not Enabled then
      Exit;
  RequestFocus;
  Handled := True;
  Repaint;
  R := ScreenRect;
  if UIContains(R, P.X, P.Y) then
      SetValue(ValueAt(P.X));
end;

procedure TUISlider.DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean);
var
  R: TUIRect;
begin
  if not Enabled then
      Exit;
  { The scene holds the pointer for us while the button is down, so a drag that
    runs off the track still steers the value. }
  if not IsPressed then
      Exit;
  R := ScreenRect;
  SetValue(ValueAt(P.X));
  Handled := True;
end;

procedure TUISlider.DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean);
begin
  if not Enabled then
      Exit;
  case K.Key of
    UIKey_Left: begin Nudge(-1); Handled := True; end;
    UIKey_Right: begin Nudge(1); Handled := True; end;
    UIKey_Home: begin SetValue(FMin); Handled := True; end;
    UIKey_End: begin SetValue(FMax); Handled := True; end;
    UIKey_Up: begin Nudge(1); Handled := True; end;
    UIKey_Down: begin Nudge(-1); Handled := True; end;
  end;
end;

{ ------------------------------- TUIGroupBox ------------------------------ }

constructor TUIGroupBox.Create;
begin
  inherited Create;
  FCaption := 'Group';
  FContentPad := 12;
  HitTestable := False;
end;

function TUIGroupBox.ContentRect: TUIRect;
var
  R: TUIRect;
begin
  R := ScreenRect;
  Result := UIRect(R[0, 0] + FContentPad, R[0, 1] + FContentPad + Theme.FontSmall,
    R[1, 0] - FContentPad, R[1, 1] - FContentPad);
end;

procedure TUIGroupBox.DoPaint(D: TDrawEngine);
var
  R, Cap: TUIRect;
  Th: TUITheme;
  X0, X1, CapW, Y, H: TDEFloat;
begin
  Th := Theme;
  R := ScreenRect;
  Y := R[0, 1];
  H := Y + 1;
  { A card covers the frame before the border goes down; without it the frame
    is an outline and the page behind shows through.  The fill is lifted a few
    steps off the panel colour, otherwise a card on a dark theme reads as a
    hole in the picture rather than as a surface above it. }
  if FCard then
      D.FillBox(UIRect(R[0, 0], Y, R[1, 0], R[1, 1]),
        DEColor(Min(1, Th.PanelBg[0] + 0.035), Min(1, Th.PanelBg[1] + 0.04),
        Min(1, Th.PanelBg[2] + 0.05), 1));
  { Top edge in two pieces with the caption in the gap, the other three edges
    solid: four filled bars, so both backends draw the same single pixel row. }
  CapW := UITextWidth(D, FCaption, Th.FontSmall);
  X0 := R[0, 0] + 6;
  X1 := X0 + CapW + Th.Gap;
  if X1 > R[1, 0] then
      X1 := R[1, 0];
  D.FillBox(UIRect(R[0, 0], Y, X0, H), Th.PanelStroke);
  D.FillBox(UIRect(X1, Y, R[1, 0], H), Th.PanelStroke);
  D.FillBox(UIRect(R[0, 0], R[1, 1] - 1, R[1, 0], R[1, 1]), Th.PanelStroke);
  D.FillBox(UIRect(R[0, 0], Y, R[0, 0] + 1, R[1, 1]), Th.PanelStroke);
  D.FillBox(UIRect(R[1, 0] - 1, Y, R[1, 0], R[1, 1]), Th.PanelStroke);
  Cap := UIRect(X0 + Th.Gap * 0.5, Y - 9, X1, Y + 9);
  { On a card the caption sits in the border gap, so it needs the same backing
    as the body: over a photograph an unstroked caption is unreadable. }
  if FCard then
      D.FillBox(UIRect(Cap[0, 0] - 3, Y - 11, Cap[1, 0] + 3, Y + 11),
        DEColor(Th.PanelBg[0], Th.PanelBg[1], Th.PanelBg[2], 1));
  { A card carries its caption on its own surface, so it can use the full ink
    colour; the muted grey is for an outline that sits on the page itself. }
  if FCard then
      UIDrawTextLeft(D, Cap, UIFitText(D, FCaption, Th.FontSmall, UIRectWidth(Cap)),
        Th.FontSmall, Th.Ink)
  else
      UIDrawTextLeft(D, Cap, UIFitText(D, FCaption, Th.FontSmall, UIRectWidth(Cap)),
        Th.FontSmall, Th.Muted);
end;
end.
