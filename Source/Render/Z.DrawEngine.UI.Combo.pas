unit Z.DrawEngine.UI.Combo;

{
  A drop-down list: one line showing the current choice, and a menu that opens
  under it.

  The drop-down is a TUIMenu on purpose.  A combo's popup has exactly the same
  contract as a menu - it takes the modal stack, it closes on Esc or on the
  first press outside, arrows walk it, Enter fires the highlighted row - so
  reusing the menu means those paths are the ones the popup layer already tests
  instead of a second implementation that would need its own tests.

  What the combo adds on top of a menu: the closed-state face (current text, a
  chevron, the focus ring), Up/Down changing the value while the drop is shut,
  and OnChange.

  Selection is reported by index, not by caption: the menu hands the clicked
  TUIMenuItem back, and the combo keeps the items it built in the same order, so
  two entries with the same caption still resolve to the right index.
}

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core, Z.DrawEngine.UI.Widgets, Z.DrawEngine.UI.Popup;

type
  TUICombo = class(TUIView)
  private
    FItems: TStringList;
    FItemIndex: Integer;
    FOnChange: TNotifyEvent;
    FDrop: TUIMenu;
    FDroppedItems: TList;
    FMaxRows: Integer;
    procedure SetItemIndex(const V: Integer);
    procedure ItemClicked(Sender: TObject);
    function StepIndex(Delta: Integer): Integer;
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean); override;
    procedure DoBoundsChanged; override;
    { AutoSize: one line face, i.e. exactly a row. }
    procedure DoAutoSize; override;
  public
    constructor Create; override;
    destructor Destroy; override;
    { Call after changing Items from the outside, the way TUIList asks. }
    procedure ItemsChanged;
    { Opens the drop under the closed face.  The menu positions and sizes itself. }
    procedure Drop;
    procedure CloseDrop;
    function IsDropped: Boolean;
    property Items: TStringList read FItems;
    property ItemIndex: Integer read FItemIndex write SetItemIndex;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    { Rows shown at once; the menu grows past it up to the scene edge. }
    property MaxRows: Integer read FMaxRows write FMaxRows;
  end;

implementation

constructor TUICombo.Create;
begin
  inherited Create;
  HitTestable := True;
  TabStop := True;
  Cursor := ucHand;
  Name := 'combo';
  FItems := TStringList.Create;
  FItemIndex := -1;
  FMaxRows := 8;
  FDroppedItems := TList.Create;
end;

destructor TUICombo.Destroy;
begin
  if FDrop <> nil then
    begin
      FDrop.Close;
      FreeAndNil(FDrop);
    end;
  FDroppedItems.Free;
  FItems.Free;
  inherited;
end;

procedure TUICombo.DoBoundsChanged;
begin
  inherited DoBoundsChanged;
  CloseDrop;
end;

procedure TUICombo.DoAutoSize;
begin
  Bounds := UIRectWH(Left, Top, Width, Theme.RowHeight);
end;

procedure TUICombo.ItemsChanged;
begin
  if FItemIndex >= FItems.Count then
      FItemIndex := FItems.Count - 1;
  Repaint;
end;

procedure TUICombo.SetItemIndex(const V: Integer);
var
  N: Integer;
begin
  N := V;
  if N < -1 then
      N := -1;
  if N >= FItems.Count then
      N := FItems.Count - 1;
  if N = FItemIndex then
      Exit;
  FItemIndex := N;
  Repaint;
  if Assigned(FOnChange) then
      FOnChange(Self);
end;

function TUICombo.StepIndex(Delta: Integer): Integer;
var
  N: Integer;
begin
  N := FItemIndex;
  if FItems.Count = 0 then
      Exit(-1);
  if N < 0 then
      N := 0
  else
    begin
      N := N + Delta;
      if N < 0 then
          N := FItems.Count - 1;
      if N >= FItems.Count then
          N := 0;
    end;
  Result := N;
end;

procedure TUICombo.DoPaint(D: TDrawEngine);
var
  R, TextR: TUIRect;
  Th: TUITheme;
  S: SystemString;
  Chevr: TDEColor;
begin
  Th := Theme;
  R := ScreenRect;
  D.FillBox(R, Th.FieldBg);
  if Focused then
      UIFrame(D, R, Th.FieldStrokeFocus, Round(Th.Stroke) + 1)
  else
      UIFrame(D, R, Th.FieldStroke, Round(Th.Stroke));

  if (FItemIndex >= 0) and (FItemIndex < FItems.Count) then
      S := FItems[FItemIndex]
  else
      S := '';
  TextR := UIRect(R[0, 0] + Th.PadX, R[0, 1], R[1, 0] - Th.PadX - 16, R[1, 1]);
  if S = '' then
    begin
      UIDrawTextLeft(D, TextR, '', Th.FontSize, Th.Ink);
    end
  else
      UIDrawTextLeft(D, TextR, UIFitText(D, S, Th.FontSize, UIRectWidth(TextR)),
        Th.FontSize, Th.Ink);

  { The chevron: two lines, like every other glyph in this layer - a drawn glyph
    would differ between the backends, a line does not. }
  if IsDropped then
      Chevr := Th.Accent
  else
      Chevr := Th.Muted;
  D.DrawLine(Vec2(R[1, 0] - Th.PadX - 9, (R[0, 1] + R[1, 1]) * 0.5 - 4),
    Vec2(R[1, 0] - Th.PadX - 4, (R[0, 1] + R[1, 1]) * 0.5), Chevr, 1.6);
  D.DrawLine(Vec2(R[1, 0] - Th.PadX - 4, (R[0, 1] + R[1, 1]) * 0.5),
    Vec2(R[1, 0] - Th.PadX + 1, (R[0, 1] + R[1, 1]) * 0.5 - 4), Chevr, 1.6);
end;

function TUICombo.IsDropped: Boolean;
begin
  Result := (FDrop <> nil) and (FDrop.Parent <> nil);
end;

procedure TUICombo.Drop;
var
  I: Integer;
  It: TUIMenuItem;
  R: TUIRect;
  H: TDEFloat;
  Th: TUITheme;
begin
  if IsDropped or (Scene = nil) or (FItems.Count = 0) then
      Exit;
  Th := Theme;
  if FDrop = nil then
    begin
      FDrop := TUIMenu.Create;
      FDrop.Name := 'combo-drop';
      { The width follows the combo, not the longest caption: a combo reads as
        one control, and a wider drop would look detached from it. }
      FDrop.MinWidth := 0;
    end;
  FDrop.ClearItems;
  FDroppedItems.Clear;
  for I := 0 to FItems.Count - 1 do
    begin
      It := FDrop.AddItem(FItems[I], ItemClicked);
      It.Checked := (I = FItemIndex);
      FDroppedItems.Add(It);
    end;
  H := FItems.Count * Th.RowHeight + Th.PadY * 2 + 4;
  if FItems.Count > FMaxRows then
      H := FMaxRows * Th.RowHeight + Th.PadY * 2 + 4;
  R := ScreenRect;
  FDrop.DropWidth := UIRectWidth(R);
  FDrop.DropHeight := H;
  FDrop.Popup(Scene, R[0, 0], R[1, 1]);
  Repaint;
end;

procedure TUICombo.CloseDrop;
begin
  if FDrop = nil then
      Exit;
  if FDrop.Parent <> nil then
      FDrop.Close;
  Repaint;
end;

procedure TUICombo.ItemClicked(Sender: TObject);
var
  I: Integer;
begin
  I := FDroppedItems.IndexOf(Sender);
  if I >= 0 then
      SetItemIndex(I);
  Repaint;
end;

procedure TUICombo.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
begin
  RequestFocus;
  Handled := True;
  if IsDropped then
      CloseDrop
  else
      Drop;
end;

procedure TUICombo.DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean);
begin
  if IsDropped then
    begin
      { The menu has the focus while it is open; reaching here means the drop is
        already gone or was closed from underneath. }
      Handled := False;
      Exit;
    end;
  case K.Key of
    UIKey_Down: begin SetItemIndex(StepIndex(1)); Handled := True; end;
    UIKey_Up: begin SetItemIndex(StepIndex(-1)); Handled := True; end;
    UIKey_Home: begin SetItemIndex(0); Handled := True; end;
    UIKey_End: begin SetItemIndex(FItems.Count - 1); Handled := True; end;
    UIKey_Enter, UIKey_Space: begin Drop; Handled := True; end;
  end;
end;

end.
