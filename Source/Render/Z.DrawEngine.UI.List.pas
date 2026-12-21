unit Z.DrawEngine.UI.List;

{
  Virtualised single-selection list.

  Why "virtualised" and not "scrollable panel": the UI layer has no clipping
  rectangle yet, and a scroll container without clipping spills its children over
  the frame.  A list does not need clipping if it never draws a partially visible
  row: it scrolls by whole rows and only paints the rows that fit.  That is also
  what a list wants for performance - with ten thousand items the paint cost is
  the size of the window, not of the data.

  Consequences worth knowing:
    * scroll position is a row index (ScrollRows), not a pixel offset, so no row
      is ever half drawn and no clip is needed;
    * ItemIndex and ScrollRows are clamped against each other, so the selected
      row is always on screen after a keyboard move (EnsureVisible);
    * the scrollbar is drawn only as a position indicator: dragging it is a P5
      concern, the wheel and the keyboard drive the scroll here.
}

{ Delphi rejects the MODE directive; FPC needs it for Delphi semantics. }
{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine, Z.DrawEngine.UI.Types,
  Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core, Z.DrawEngine.UI.Image;

type
  TUIList = class(TUIView)
  private
    FItems: TStringList;
    FItemIndex: Integer;
    FScrollRows: Integer;
    FOnChange: TNotifyEvent;
    FShowScrollbar: Boolean;
    FShowFrame: Boolean;
    FBarDrag: Boolean;
    { touch: dragging the body pans the list instead of selecting a row }
    FPanDrag: Boolean;
    FPanY: TDEFloat;
    FPanRows: Integer;
    FBarWidth: TDEFloat;
    { Kinetic scroll: the row velocity a pan leaves behind, and the fractional
      rows carried between frames.  Whole rows only, because the list never
      paints a half row - the accumulator is what keeps a slow flick from
      stalling at zero. }
    FVelocity: TDEFloat;
    FPending: TDEFloat;
    FKinetic: Boolean;
    FPrevY: TDEFloat;
    FPrevTime: Double;
    FVisibleRowsWanted: Integer;
    { Optional chrome: a row height of its own, a right hand column of detail
      text, a leading icon, an empty state, zebra striping.  All off by default,
      so an existing list is untouched. }
    FRowHeight: Integer;
    FDetails: TStringList;
    FIconPaths: TStringList;
    FIconCache: TUIImageCache;
    FShowIcons: Boolean;
    FIconSize: TDEFloat;
    FEmptyText: SystemString;
    FAltRows: Boolean;
    FHoverRow: Integer;
    { Multi selection keeps ItemIndex as the focus (the row the keyboard walks
      from) and marks the rest.  A TList of set indices is enough: rows are
      dense and few. }
    FMultiSelect: Boolean;
    FSelected: TBits;
    { Filter: a substring match over the caption and the detail column.  The view
      is an index map so the data list is never rebuilt - selection, icons and
      details keep pointing at the same row - and an empty filter is the identity
      map, which is why an unfiltered list costs nothing. }
    FFilter: SystemString;
    FView: array of Integer;
    procedure BuildView;
    function RowCount: Integer;
    function DataOf(const Row: Integer): Integer;
    function ViewOf(const DataIndex: Integer): Integer;
    procedure SetFilter(const S: SystemString);
    procedure SetRowHeight(const V: Integer);
    procedure SetMultiSelect(const V: Boolean);
    procedure SetEmptyText(const S: SystemString);
    function EffectiveRowHeight: TDEFloat;
    procedure SyncSelection;
    procedure ClearSelection;
    { TBits has no ClearAll in Delphi: shrinking to zero and back to the row
      count is the documented way to zero every bit, and it keeps the size in
      step with Items in one place. }
    procedure ClearSelectedBits;
    procedure SelectRange(const A, B: Integer);
    function SelCount: Integer;
    procedure SetItemIndex(const V: Integer);
    procedure SetScrollRows(const V: Integer);
    procedure SetVisibleRowsWanted(const V: Integer);
    function VisibleRows: Integer;
    function MaxScrollRows: Integer;
    function RowRect(const Index: Integer): TUIRect;
    function RowAt(const Y: TDEFloat): Integer;
    procedure ScrollBarRects(out Track, Thumb: TUIRect);
    function RowsFromBarY(const Y: TDEFloat): Integer;
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoMouseWheel(const P: TUIPointerEvent; var Handled: Boolean); override;
    procedure DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean); override;
    procedure DoBoundsChanged; override;
    { AutoSize: the list takes VisibleRowsWanted rows plus its two border rows. }
    procedure DoAutoSize; override;
    { Runs the flick after the finger is gone. }
    procedure DoTick(const Dt: Double); override;
  public
    constructor Create; override;
    destructor Destroy; override;

    { Call after mutating Items so the scroll position and the selection are
      re-clamped; the list cannot see a TStringList mutation by itself. }
    procedure ItemsChanged;
    { Bar rectangles in screen space, for hosts that paint their own chrome. }
    procedure GetScrollBar(out Track, Thumb: TUIRect);
    procedure EnsureVisible(const Index: Integer);
    function VisibleCount: Integer;

    property Items: TStringList read FItems;
    property ItemIndex: Integer read FItemIndex write SetItemIndex;
    property ScrollRows: Integer read FScrollRows write SetScrollRows;
    property ShowScrollbar: Boolean read FShowScrollbar write FShowScrollbar;
    { Off when the list fills a window content area: the window already draws a
      frame around it, and two nested 1 px frames read as a double line. }
    property ShowFrame: Boolean read FShowFrame write FShowFrame;
    { Bar width in pixels.  4 reads as a hairline with a mouse; a finger needs
      about 10, so a touch host widens it (and the grab zone with it). }
    property BarWidth: TDEFloat read FBarWidth write FBarWidth;
    { Rows an AutoSize list asks for.  Six is a comfortable default for a
      dialog; a page that wants a short or a tall list sets it before AutoSize. }
    property VisibleRowsWanted: Integer read FVisibleRowsWanted write SetVisibleRowsWanted;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;

    { --- optional chrome, for game and tool windows --- }
    { A row height of its own.  0 follows the theme.  A 44 px row is comfortable
      for a finger, a 28 px row fits more inventory slots on a desktop. }
    property RowHeight: Integer read FRowHeight write SetRowHeight;
    { Right hand column: price, count, level.  Kept parallel to Items; a short
      list simply leaves the tail empty.  Drawn in FontSmall and Muted so it
      reads as secondary. }
    property Details: TStringList read FDetails;
    { Leading icon per row, as file paths, parallel to Items.  Set IconCache to
      share decoded bitmaps between lists (a shop and an inventory show the same
      item).  nil means no icons are drawn. }
    property IconPaths: TStringList read FIconPaths;
    property IconCache: TUIImageCache read FIconCache write FIconCache;
    property ShowIcons: Boolean read FShowIcons write FShowIcons;
    property IconSize: TDEFloat read FIconSize write FIconSize;
    { Shown centred when there are no items: "no items", "nothing equipped". }
    property EmptyText: SystemString read FEmptyText write SetEmptyText;
    { Zebra stripes.  Cheap, and on a dense list it is the difference between
      rows you can follow and a wall of text. }
    property AltRows: Boolean read FAltRows write FAltRows;
    { Ctrl+click toggles, Shift+click extends from the focus row. }
    property MultiSelect: Boolean read FMultiSelect write SetMultiSelect;
    property SelectedCount: Integer read SelCount;
    function IsSelected(const Index: Integer): Boolean;
    procedure SetSelected(const Index: Integer; const V: Boolean);
    procedure SelectAll;
    procedure ClearSel;

    { --- filtering, the one list feature every table-like screen needs --- }
    { Case-insensitive substring over the caption and the detail column.  The
      data list, the selection and the icons stay as they are; only the rows the
      list shows change, and the scroll position is re-clamped. }
    property Filter: SystemString read FFilter write SetFilter;
    { Rows that pass the filter, i.e. what the user can see, not Items.Count. }
    function FilteredCount: Integer;
  end;

implementation

{ ---------------------------------- TUIList ------------------------------- }

constructor TUIList.Create;
begin
  inherited Create;
  HitTestable := True;
  Focusable := True;
  TabStop := True;
  Cursor := ucHand;
  FItems := TStringList.Create;
  FItemIndex := -1;
  FScrollRows := 0;
  FShowScrollbar := True;
  FShowFrame := True;
  FBarDrag := False;
  FPanDrag := False;
  FBarWidth := 4;
  FVelocity := 0;
  FPending := 0;
  FKinetic := False;
  FVisibleRowsWanted := 6;
  FPrevTime := 0;
  FRowHeight := 0;
  FDetails := TStringList.Create;
  FIconPaths := TStringList.Create;
  FIconCache := nil;
  FShowIcons := False;
  FIconSize := 18;
  FEmptyText := '';
  FAltRows := False;
  FHoverRow := -1;
  FMultiSelect := False;
  FSelected := TBits.Create;
  FFilter := '';
  SetLength(FView, 0);
end;

{ --------------------------------- filtering ------------------------------ }

procedure TUIList.BuildView;
var
  I, N: Integer;
  Needle: SystemString;
  Hit: Boolean;
begin
  SetLength(FView, 0);
  if FFilter = '' then
      Exit;
  Needle := LowerCase(FFilter);
  N := 0;
  SetLength(FView, FItems.Count);
  for I := 0 to FItems.Count - 1 do
    begin
      Hit := Pos(Needle, LowerCase(FItems[I])) > 0;
      if (not Hit) and (FDetails <> nil) and (I < FDetails.Count) then
          Hit := Pos(Needle, LowerCase(FDetails[I])) > 0;
      if Hit then
        begin
          FView[N] := I;
          Inc(N);
        end;
    end;
  SetLength(FView, N);
end;

function TUIList.RowCount: Integer;
begin
  if FFilter = '' then
      Result := FItems.Count
  else
      Result := Length(FView);
end;

function TUIList.FilteredCount: Integer;
begin
  Result := RowCount;
end;

function TUIList.DataOf(const Row: Integer): Integer;
begin
  if FFilter = '' then
      Result := Row
  else if (Row >= 0) and (Row < Length(FView)) then
      Result := FView[Row]
  else
      Result := -1;
end;

function TUIList.ViewOf(const DataIndex: Integer): Integer;
var
  I: Integer;
begin
  if FFilter = '' then
      Exit(DataIndex);
  for I := 0 to Length(FView) - 1 do
      if FView[I] = DataIndex then
          Exit(I);
  Result := -1;
end;

procedure TUIList.SetFilter(const S: SystemString);
begin
  if FFilter = S then
      Exit;
  FFilter := S;
  BuildView;
  SetScrollRows(FScrollRows);
  Repaint;
end;

function TUIList.EffectiveRowHeight: TDEFloat;
begin
  if FRowHeight > 0 then
      Result := FRowHeight
  else
      Result := Theme.RowHeight;
  if Result < 8 then
      Result := 8;
end;

procedure TUIList.SetRowHeight(const V: Integer);
begin
  if FRowHeight = V then
      Exit;
  FRowHeight := V;
  if AutoSize then
      AutoSizeSelf;
  SetScrollRows(FScrollRows);
  Repaint;
end;

procedure TUIList.SetEmptyText(const S: SystemString);
begin
  if FEmptyText = S then
      Exit;
  FEmptyText := S;
  Repaint;
end;

procedure TUIList.SetMultiSelect(const V: Boolean);
begin
  if FMultiSelect = V then
      Exit;
  FMultiSelect := V;
  if not V then
      ClearSelection;
  Repaint;
end;

procedure TUIList.SyncSelection;
begin
  FSelected.Size := FItems.Count;
end;

procedure TUIList.ClearSelectedBits;
begin
  FSelected.Size := 0;
  if FItems <> nil then
      FSelected.Size := FItems.Count;
end;

procedure TUIList.ClearSelection;
begin
  ClearSelectedBits;
  Repaint;
end;

function TUIList.IsSelected(const Index: Integer): Boolean;
begin
  Result := (Index >= 0) and (Index < FSelected.Size) and FSelected[Index];
end;

procedure TUIList.SetSelected(const Index: Integer; const V: Boolean);
begin
  if (Index < 0) or (Index >= FItems.Count) then
      Exit;
  if FSelected.Size < FItems.Count then
      SyncSelection;
  if FSelected[Index] = V then
      Exit;
  FSelected[Index] := V;
  Repaint;
end;

procedure TUIList.SelectAll;
var
  I: Integer;
begin
  FSelected.Size := FItems.Count;
  for I := 0 to FItems.Count - 1 do
      FSelected[I] := True;
  Repaint;
end;

procedure TUIList.ClearSel;
begin
  ClearSelectedBits;
  Repaint;
end;

function TUIList.SelCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to FSelected.Size - 1 do
      if FSelected[I] then
          Inc(Result);
end;

procedure TUIList.SelectRange(const A, B: Integer);
var
  I, Lo, Hi: Integer;
begin
  Lo := Min(A, B);
  Hi := Max(A, B);
  FSelected.Size := FItems.Count;
  for I := Lo to Hi do
      if (I >= 0) and (I < FItems.Count) then
          FSelected[I] := True;
  Repaint;
end;

procedure TUIList.SetVisibleRowsWanted(const V: Integer);
begin
  if V < 1 then
      Exit;
  if FVisibleRowsWanted = V then
      Exit;
  FVisibleRowsWanted := V;
  if AutoSize then
      AutoSizeSelf;
  Repaint;
end;

procedure TUIList.DoAutoSize;
begin
  Bounds := UIRectWH(Left, Top, Width,
    FVisibleRowsWanted * EffectiveRowHeight + 2);
end;

{ Maps a pointer Y over the scrollbar to a row.  The thumb travels over the free
  length of the track, so the formula uses (track - thumb) as the range and the
  thumb centre as the anchor; anything shorter leaves the first or last page
  unreachable at the ends. }
function TUIList.RowsFromBarY(const Y: TDEFloat): Integer;
var
  Track, Thumb: TUIRect;
  Span, T: TDEFloat;
begin
  ScrollBarRects(Track, Thumb);
  Span := UIRectHeight(Track) - UIRectHeight(Thumb);
  if Span <= 0 then
      Exit(0);
  T := (Y - Track[0, 1] - UIRectHeight(Thumb) * 0.5) / Span;
  if T < 0 then
      T := 0;
  if T > 1 then
      T := 1;
  Result := Round(T * MaxScrollRows);
end;

destructor TUIList.Destroy;
begin
  FreeAndNil(FItems);
  FreeAndNil(FDetails);
  FreeAndNil(FIconPaths);
  FreeAndNil(FSelected);
  inherited Destroy;
end;

function TUIList.VisibleCount: Integer;
begin
  Result := VisibleRows;
end;

function TUIList.VisibleRows: Integer;
var
  H: TDEFloat;
begin
  H := Height - 2;
  Result := Trunc(H / EffectiveRowHeight);
  if Result < 1 then
      Result := 1;
end;

function TUIList.MaxScrollRows: Integer;
begin
  Result := RowCount - VisibleRows;
  if Result < 0 then
      Result := 0;
end;

procedure TUIList.GetScrollBar(out Track, Thumb: TUIRect);
begin
  ScrollBarRects(Track, Thumb);
end;

procedure TUIList.ItemsChanged;
begin
  if FItemIndex >= FItems.Count then
      FItemIndex := FItems.Count - 1;
  if (FFilter <> '') or (Length(FView) > 0) then
      BuildView;
  SyncSelection;
  SetScrollRows(FScrollRows);
  Repaint;
end;

procedure TUIList.SetItemIndex(const V: Integer);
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

procedure TUIList.SetScrollRows(const V: Integer);
var
  N: Integer;
begin
  N := V;
  if N > MaxScrollRows then
      N := MaxScrollRows;
  if N < 0 then
      N := 0;
  if N = FScrollRows then
      Exit;
  FScrollRows := N;
  Repaint;
end;

procedure TUIList.EnsureVisible(const Index: Integer);
var
  V: Integer;
begin
  if Index < 0 then
      Exit;
  { Index is a data row; the scroll position counts visible rows. }
  V := ViewOf(Index);
  if V < 0 then
      Exit;
  if V < FScrollRows then
      SetScrollRows(V)
  else if V >= FScrollRows + VisibleRows then
      SetScrollRows(V - VisibleRows + 1);
end;

procedure TUIList.DoBoundsChanged;
begin
  inherited DoBoundsChanged;
  SetScrollRows(FScrollRows);
end;

function TUIList.RowRect(const Index: Integer): TUIRect;
var
  R: TUIRect;
  Th: TUITheme;
  RB: TDEFloat;
begin
  Th := Theme;
  R := ScreenRect;
  RB := R[1, 0] - 1;
  if FShowScrollbar then
      RB := RB - (Th.PadY * 0.5 + 6);
  Result := UIRect(R[0, 0] + 1, R[0, 1] + 1 + Index * EffectiveRowHeight, RB,
    R[0, 1] + 1 + (Index + 1) * EffectiveRowHeight);
end;

function TUIList.RowAt(const Y: TDEFloat): Integer;
var
  R: TUIRect;
  Local: TDEFloat;
begin
  Result := -1;
  R := ScreenRect;
  if (Y < R[0, 1] + 1) or (Y >= R[1, 1] - 1) then
      Exit;
  Local := Y - (R[0, 1] + 1);
  Result := FScrollRows + Trunc(Local / EffectiveRowHeight);
  if Result >= RowCount then
      Result := -1
  else if Result >= 0 then
      Result := DataOf(Result);
end;

procedure TUIList.ScrollBarRects(out Track, Thumb: TUIRect);
var
  R, T: TUIRect;
  Th: TUITheme;
  W, TrackH, ThumbH, T0: TDEFloat;
  MaxS: Integer;
begin
  Th := Theme;
  R := ScreenRect;
  W := FBarWidth;
  T := UIRect(R[1, 0] - 1 - W - 2, R[0, 1] + 3, R[1, 0] - 3, R[1, 1] - 3);
  Track := T;
  TrackH := UIRectHeight(T);
  MaxS := MaxScrollRows;
  if (MaxS <= 0) or (RowCount = 0) then
    begin
      Thumb := UIRectWH(0, 0, 0, 0);
      Exit;
    end;
  ThumbH := TrackH * VisibleRows / RowCount;
  if ThumbH < 20 then
      ThumbH := 20;
  if ThumbH > TrackH then
      ThumbH := TrackH;
  T0 := (TrackH - ThumbH) * (FScrollRows / MaxS);
  Thumb := UIRectWH(T[0, 0], T[0, 1] + T0, W, ThumbH);
  Track := UIRectWH(T[0, 0], T[0, 1], W, TrackH);
end;

procedure TUIList.DoPaint(D: TDrawEngine);
var
  R, RR, Track, Thumb, TextR, IconR, DetailR: TUIRect;
  Th: TUITheme;
  I, Row: Integer;
  Sel: Boolean;
  HoverBg: TDEColor;
  InkC: TDEColor;
  Pad, X, DW, Sz: TDEFloat;
  MR: TMRaster;
begin
  Th := Theme;
  R := ScreenRect;
  D.FillBox(R, Th.FieldBg);
  if FShowFrame then
    begin
      if Focused then
          UIFrame(D, R, Th.FieldStrokeFocus, Round(Th.Stroke))
      else
          UIFrame(D, R, Th.FieldStroke, Round(Th.Stroke));
    end
  else if Focused then
      UIFrame(D, UIInflate(R, -1.5), Th.FocusRing, 2);

  { Only the rows that fit are touched: this is the whole point of the list, and
    it is also why no clipping rectangle is needed. }
  if RowCount = 0 then
    begin
      if FEmptyText <> '' then
          UIDrawTextCentered(D, UIInflate(R, -4),
            UIFitText(D, FEmptyText, Th.FontSize, UIRectWidth(R) - 8),
            Th.FontSize, Th.Muted);
    end
  else
    for I := 0 to VisibleRows - 1 do
      begin
        Row := FScrollRows + I;
        if Row >= RowCount then
            Break;
        Row := DataOf(Row);
        if Row < 0 then
            Break;
        RR := RowRect(I);
        Sel := IsSelected(Row) or (Row = FItemIndex);
        if FAltRows and Odd(Row) then
            D.FillBox(RR, DEColor(Th.Ink[0], Th.Ink[1], Th.Ink[2], 0.035));
        if Row = FHoverRow then
            D.FillBox(RR, DEColor(Th.Ink[0], Th.Ink[1], Th.Ink[2], 0.07));
        if Sel then
            D.FillBox(RR, DEColor(Th.Accent[0], Th.Accent[1], Th.Accent[2], 0.28));
        { A 3 px accent strip marks the focus row, so multi selection and the
          keyboard cursor stay distinguishable. }
        if (Row = FItemIndex) and Focused then
            D.FillBox(UIRectWH(RR[0, 0], RR[0, 1] + 2, 3, UIRectHeight(RR) - 4),
              Th.Accent);

        Pad := Th.PadX;
        X := RR[0, 0] + Pad;
        if (Row = FItemIndex) and Focused then
            X := X + 3;
        if FShowIcons and (FIconCache <> nil) and (Row < FIconPaths.Count) then
          begin
            MR := FIconCache.Get(FIconPaths[Row]);
            if MR <> nil then
              begin
                Sz := FIconSize;
                if Sz <= 0 then
                    Sz := 18;
                IconR := UIRectWH(X, RR[0, 1] + (UIRectHeight(RR) - Sz) * 0.5, Sz, Sz);
                D.DrawPicture(MR, RectV2(0, 0, MR.Width, MR.Height),
                  RectV2(IconR[0, 0], IconR[0, 1], IconR[1, 0], IconR[1, 1]), 1);
                X := IconR[1, 0] + 6;
              end;
          end;

        DW := 0;
        if (FDetails <> nil) and (Row < FDetails.Count) and (FDetails[Row] <> '') then
          begin
            DW := Min(160, UIRectWidth(RR) * 0.45);
            DetailR := UIRect(RR[1, 0] - Pad - DW, RR[0, 1], RR[1, 0] - Pad, RR[1, 1]);
            UIDrawTextRight(D, DetailR,
              UIFitText(D, FDetails[Row], Th.FontSmall, DW),
              Th.FontSmall, Th.Muted);
            DW := DW + 8;
          end;

        TextR := UIRect(X, RR[0, 1], RR[1, 0] - Pad - DW, RR[1, 1]);
        if not Enabled then
            InkC := Th.Muted
        else
            InkC := Th.Ink;
        UIDrawTextLeft(D, TextR, UIFitText(D, FItems[Row], Th.FontSize,
          Max(8, UIRectWidth(TextR))), Th.FontSize, InkC);
      end;

  { A one-pixel separator under the list edge is enough to say "this scrolls";
    the bar itself is the position indicator. }
  if FShowScrollbar then
    begin
      ScrollBarRects(Track, Thumb);
      if (UIRectHeight(Thumb) > 0) and (RowCount > VisibleRows) then
        begin
          HoverBg := DEColor(Th.TrackBg[0], Th.TrackBg[1], Th.TrackBg[2], 0.9);
          D.FillBox(Track, HoverBg);
          D.FillBox(Thumb, Th.ThumbBg);
        end;
    end;
end;

procedure TUIList.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
var
  Row: Integer;
  Track, Thumb: TUIRect;
  R: TUIRect;
begin
  if not Enabled then
      Exit;
  RequestFocus;
  Handled := True;
  if FShowScrollbar and (RowCount > VisibleRows) then
    begin
      ScrollBarRects(Track, Thumb);
      R := Track;
      R[0, 0] := Track[0, 0] - FBarWidth - 2;
      R[1, 0] := Track[1, 0] + FBarWidth + 2;
      if UIContains(R, P.X, P.Y) then
        begin
          { Grab the bar: the thumb jumps under the pointer, then follows it. }
          FBarDrag := True;
          SetScrollRows(RowsFromBarY(P.Y));
          Exit;
        end;
    end;
  Row := RowAt(P.Y);
  if Row >= 0 then
    begin
      if FMultiSelect and P.Ctrl then
        begin
          SetSelected(Row, not IsSelected(Row));
          SetItemIndex(Row);
        end
      else if FMultiSelect and P.Shift and (FItemIndex >= 0) then
        begin
          SelectRange(FItemIndex, Row);
          SetItemIndex(Row);
        end
      else
        begin
          if FMultiSelect then
            begin
              ClearSelectedBits;
            end;
          SetItemIndex(Row);
          if FMultiSelect then
              SetSelected(Row, True);
        end;
    end;
  { Body drag pans on touch, and by inertia afterwards.  The row under the
    finger was already selected on press, which is what a tap means; the drag
    only changes the scroll. }
  if RowCount > VisibleRows then
    begin
      FPanDrag := True;
      FPanY := P.Y;
      FPanRows := FScrollRows;
      FPrevY := P.Y;
      FPrevTime := Now * 86400;
      FVelocity := 0;
      FPending := 0;
      FKinetic := False;
    end;
end;


procedure TUIList.DoMouseMove(const P: TUIPointerEvent; var Handled: Boolean);
var
  Rows, Dt, NowS: Double;
  HR: Integer;
begin
  if not Enabled then
      Exit;
  { Hover: one row highlight follows the pointer.  Repaint only on a change, so
    a mouse move inside one row costs nothing. }
  HR := RowAt(P.Y);
  if HR <> FHoverRow then
    begin
      FHoverRow := HR;
      Repaint;
    end;
  if FBarDrag and IsPressed then
    begin
      SetScrollRows(RowsFromBarY(P.Y));
      Handled := True;
    end
  else if FPanDrag and IsPressed then
    begin
      { whole rows only: the list never paints half a row, so the pan follows
        the same quantization instead of keeping a pixel offset }
      SetScrollRows(FPanRows - Trunc((P.Y - FPanY) / EffectiveRowHeight));
      { Remember how fast the finger is moving, in rows per second.  A flick
        keeps scrolling after the release; a slow drag stops dead.  The clock
        is wall time, clamped so the first event of a pan cannot divide by a
        zero interval. }
      NowS := Now * 86400;
      Dt := NowS - FPrevTime;
      if Dt > 0.001 then
        begin
          Rows := (FPrevY - P.Y) / EffectiveRowHeight;
          FVelocity := 0.6 * FVelocity + 0.4 * (Rows / Dt);
          FPrevY := P.Y;
          FPrevTime := NowS;
        end;
      Handled := True;
    end;
end;

procedure TUIList.DoMouseUp(const P: TUIPointerEvent; var Handled: Boolean);
begin
  FBarDrag := False;
  if FPanDrag then
    begin
      FPanDrag := False;
      { Above ~3 rows per second the release reads as a flick, not a stop. }
      FKinetic := Abs(FVelocity) > 3;
      FPending := 0;
    end;
  if not Enabled then
      Exit;
  { Selection already happened on press, like every list in every toolkit; the
    release only ends the pointer capture. }
  Handled := True;
end;

procedure TUIList.DoTick(const Dt: Double);
var
  Step: TDEFloat;
begin
  if not FKinetic then
      Exit;
  FPending := FPending + FVelocity * Dt;
  if Abs(FPending) >= 1 then
    begin
      Step := Int(FPending);
      FPending := FPending - Step;
      SetScrollRows(FScrollRows + Round(Step));
    end;
  { Exponential decay: a flick costs about half a second, the way a phone
    list does, and stops as soon as the motion is below one row per second or
    the list has reached an end. }
  FVelocity := FVelocity * Exp(-6.0 * Dt);
  if (Abs(FVelocity) < 1) or (FScrollRows <= 0) or (FScrollRows >= MaxScrollRows) then
      FKinetic := False;
end;

procedure TUIList.DoMouseWheel(const P: TUIPointerEvent; var Handled: Boolean);
var
  Step: Integer;
begin
  if not Enabled then
      Exit;
  if P.Wheel = 0 then
      Exit;
  if P.Wheel > 0 then
      Step := -3
  else
      Step := 3;
  SetScrollRows(FScrollRows + Step);
  Handled := True;
end;

procedure TUIList.DoKeyDown(const K: TUIKeyEvent; var Handled: Boolean);
var
  N, V: Integer;
begin
  if not Enabled then
      Exit;
  { The keyboard walks what the user can see, so it moves through the view and
    only then maps back to a data row. }
  V := ViewOf(FItemIndex);
  N := V;
  case K.Key of
    UIKey_Up:
      begin
        if N < 0 then
            N := 0
        else
            Dec(N);
        Handled := True;
      end;
    UIKey_Down:
      begin
        if N < 0 then
            N := 0
        else
            Inc(N);
        Handled := True;
      end;
    UIKey_Home:
      begin
        N := 0;
        Handled := True;
      end;
    UIKey_End:
      begin
        N := RowCount - 1;
        Handled := True;
      end;
    UIKey_Delete, 33, 34:
      begin
        { 33/34 are PageUp/PageDown: kept numeric because the shared key table
          does not name them yet. }
        if K.Key = 33 then
            N := N - VisibleRows
        else if K.Key = 34 then
            N := N + VisibleRows
        else
            Handled := False;
        if K.Key <> 46 then
            Handled := True;
      end;
  end;
  if not Handled then
      Exit;
  if N < 0 then
      N := 0;
  if N >= RowCount then
      N := RowCount - 1;
  if N < 0 then
      Exit;
  N := DataOf(N);
  if N < 0 then
      Exit;
  SetItemIndex(N);
  EnsureVisible(FItemIndex);
end;

end.
