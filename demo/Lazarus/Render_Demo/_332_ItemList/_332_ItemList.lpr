program _332_ItemList;

{
  Z UI demo 332 - the listbox a game window actually needs, and the picture
  control it sits next to.

  What this page teaches
  ----------------------
    * a row that is more than a line of text: leading icon, main label, right
      hand detail column (count, weight, level), zebra stripes, a hover row and
      a 46 px row height that a finger can hit;
    * multi selection: click selects, Ctrl+click toggles, Shift+click extends;
      the accent strip marks the keyboard cursor so the two never get confused;
    * an empty state: CLEAR EMPTY shows "nothing in the bag" instead of a void;
    * TUIImage on the right: the picture follows the selected row, Fit keeps the
      aspect, and the frame is the widget's own - no host painting involved;
    * TUIImageCache: twelve rows, eight files, each decoded once.

  What to click
  -------------
    a row            selects it; the card on the right changes
    Ctrl+click       adds or removes that row from the selection
    Shift+click      extends the selection from the cursor row
    TAKE             reports what is selected (names, not indices)
    EMPTY            empties the list and shows the empty state
    RESTOCK          refills it
    wheel / arrows   scroll and walk the rows
}

{$MODE DELPHI}{$H+}
{$APPTYPE GUI}

uses
  Interfaces, Forms, Controls, Graphics, Classes, SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core,
  Z.DrawEngine.UI.Widgets, Z.DrawEngine.UI.Window, Z.DrawEngine.UI.List,
  Z.DrawEngine.UI.Image, Z.DrawEngine.UI.Text,
  ZUIDemo.Host;

type
  TItem = record
    Name: string;
    Detail: string;
    Icon: string;
    Note: string;
  end;

const
  ITEMS: array[0..11] of TItem = (
    (Name: 'Runed blade';      Detail: 'Lv 12';  Icon: 'sword.png';  Note: 'two-hand, +18 frost'),
    (Name: 'Bulwark shield';   Detail: 'Lv 11';  Icon: 'shield.png'; Note: 'block 34%, heavy'),
    (Name: 'Elixir of focus';  Detail: 'x3';     Icon: 'potion.png'; Note: 'restores 40 mana'),
    (Name: 'Sky shard';        Detail: '320 g';  Icon: 'gem.png';    Note: 'quest item, not sellable'),
    (Name: 'Gold crown';       Detail: 'x128';   Icon: 'coin.png';   Note: 'currency'),
    (Name: 'Field notes';      Detail: '4 p';    Icon: 'scroll.png'; Note: 'reads on use'),
    (Name: 'Vault key';        Detail: '1';      Icon: 'key.png';    Note: 'opens the east vault'),
    (Name: 'Signet ring';      Detail: 'Lv 9';   Icon: 'ring.png';   Note: '+6 charisma'),
    (Name: 'Spare blade';      Detail: 'Lv 4';   Icon: 'sword.png';  Note: 'worn edge'),
    (Name: 'Tower shield';     Detail: 'Lv 14';  Icon: 'shield.png'; Note: 'tower, slow'),
    (Name: 'Mana draught';     Detail: 'x7';     Icon: 'potion.png'; Note: 'restores 15 mana'),
    (Name: 'Cut topaz';        Detail: '90 g';   Icon: 'gem.png';    Note: 'jewellery stock'));

type
  TDemo = class(TZUIDemoForm)
  private
    FWin: TUIWindow;
    FList: TUIList;
    FShot: TUIImage;
    FCache: TUIImageCache;
    FName: TUILabel;
    FNote: TUILabel;
    FCount: TUILabel;

    procedure RowChange(Sender: TObject);
    procedure TakeClick(Sender: TObject);
    procedure EmptyClick(Sender: TObject);
    procedure StockClick(Sender: TObject);
    procedure Fill;
    procedure ShowRow(const Index: Integer);
    function Media: string;
  protected
    procedure BuildScene; override;
  public
    constructor CreateNew(AOwner: TComponent; Num: Integer = 0); override;
    destructor Destroy; override;
  end;

constructor TDemo.CreateNew(AOwner: TComponent; Num: Integer);
begin
  inherited CreateNew(AOwner, Num);
end;

{ The host builds the scene inside CreateNew, so anything the layout needs has
  to be computed on demand rather than from a field set afterwards. }
function TDemo.Media: string;
begin
  Result := ExtractFilePath(ExpandFileName(ParamStr(0))) + '..\_332_ItemList\media\';
end;

destructor TDemo.Destroy;
begin
  FreeAndNil(FCache);
  inherited Destroy;
end;

procedure TDemo.Fill;
var
  I: Integer;
begin
  FList.Items.BeginUpdate;
  try
    FList.Items.Clear;
    FList.Details.Clear;
    FList.IconPaths.Clear;
    for I := 0 to High(ITEMS) do
      begin
        FList.Items.Add(ITEMS[I].Name);
        FList.Details.Add(ITEMS[I].Detail);
        FList.IconPaths.Add(Media + ITEMS[I].Icon);
      end;
  finally
    FList.Items.EndUpdate;
  end;
  FList.ItemsChanged;
  FList.ItemIndex := 0;
  ShowRow(0);
end;

procedure TDemo.ShowRow(const Index: Integer);
begin
  if (Index < 0) or (Index > High(ITEMS)) then
    begin
      FShot.PictureFile := '';
      FShot.Placeholder := 'no item';
      FName.Text := '-';
      FNote.Text := 'select a row';
      Exit;
    end;
  FShot.PictureFile := Media + ITEMS[Index].Icon;
  FName.Text := ITEMS[Index].Name;
  FNote.Text := ITEMS[Index].Note;
end;

procedure TDemo.RowChange(Sender: TObject);
begin
  ShowRow(FList.ItemIndex);
  FCount.Text := Format('%d of %d selected', [FList.SelectedCount, FList.Items.Count]);
  if (FList.ItemIndex >= 0) and (FList.ItemIndex < FList.Items.Count) then
      Say('row ' + IntToStr(FList.ItemIndex) + ': ' + FList.Items[FList.ItemIndex] +
        '   -   Ctrl+click toggles, Shift+click extends');
end;

procedure TDemo.TakeClick(Sender: TObject);
var
  I, N: Integer;
  S: string;
begin
  S := '';
  N := 0;
  for I := 0 to FList.Items.Count - 1 do
    if FList.IsSelected(I) or (I = FList.ItemIndex) then
      begin
        if S <> '' then
            S := S + ', ';
        S := S + FList.Items[I];
        Inc(N);
      end;
  if N = 0 then
      Say('TAKE: nothing selected')
  else
      Say(Format('TAKE %d: %s', [N, S]));
end;

procedure TDemo.EmptyClick(Sender: TObject);
begin
  FList.Items.Clear;
  FList.Details.Clear;
  FList.IconPaths.Clear;
  FList.ItemsChanged;
  FShot.PictureFile := '';
  FShot.Placeholder := 'empty';
  FName.Text := '-';
  FNote.Text := 'the bag is empty';
  FCount.Text := '0 of 0 selected';
  Say('list emptied - the empty state text is the widget''s own');
end;

procedure TDemo.StockClick(Sender: TObject);
begin
  Fill;
  Say('restocked: 12 rows, 8 icon files, 8 decodes');
end;

procedure TDemo.BuildScene;
var
  Lb: TUILabel;
  B: TUIButton;
  Box: TUIGroupBox;
begin
  FCache := TUIImageCache.Create;
  FWin := NewWindow('ITEM LIST  /  icons, detail column, multi select', 16, 8, 720, 470);
  FWin.Anchors := [akLeft, akTop, akRight, akBottom];

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 6, 680, 20);
  Lb.Text := 'Click a row. Ctrl+click toggles, Shift+click extends. The card on the right is a TUIImage.';
  FWin.Content.Add(Lb);

  FList := TUIList.Create;
  FList.Bounds := R(16, 32, 420, 350);
  FList.Anchors := [akLeft, akTop, akBottom];
  FList.RowHeight := 46;
  FList.ShowIcons := True;
  FList.IconSize := 32;
  FList.IconCache := FCache;
  FList.AltRows := True;
  FList.MultiSelect := True;
  FList.EmptyText := 'nothing in the bag';
  FList.OnChange := RowChange;
  FWin.Content.Add(FList);

  Box := TUIGroupBox.Create;
  Box.Caption := 'SELECTED ITEM';
  Box.Bounds := R(452, 32, 244, 350);
  Box.Anchors := [akLeft, akTop, akRight, akBottom];
  FWin.Content.Add(Box);

  FShot := TUIImage.Create;
  FShot.Bounds := R(16, 24, 208, 200);
  FShot.Anchors := [akLeft, akTop, akRight];
  FShot.Fit := ifFit;
  FShot.Cache := FCache;
  FShot.ShowFrame := True;
  FShot.Placeholder := 'no item';
  Box.Add(FShot);

  FName := TUILabel.Create;
  FName.Bounds := R(16, 232, 208, 24);
  FName.Anchors := [akLeft, akTop, akRight];
  FName.Text := '-';
  Box.Add(FName);

  FNote := TUILabel.Create;
  FNote.Bounds := R(16, 256, 208, 36);
  FNote.Anchors := [akLeft, akTop, akRight];
  FNote.Text := 'select a row';
  Box.Add(FNote);

  FCount := TUILabel.Create;
  FCount.Bounds := R(16, 300, 208, 24);
  FCount.Anchors := [akLeft, akTop, akRight];
  FCount.Text := '0 of 0 selected';
  Box.Add(FCount);

  B := TUIButton.Create;
  B.Caption := 'TAKE';
  B.Bounds := R(16, 392, 130, 34);
  B.Anchors := [akLeft, akBottom];
  B.OnClick := TakeClick;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'EMPTY';
  B.Bounds := R(154, 392, 130, 34);
  B.Anchors := [akLeft, akBottom];
  B.OnClick := EmptyClick;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'RESTOCK';
  B.Bounds := R(292, 392, 130, 34);
  B.Anchors := [akLeft, akBottom];
  B.OnClick := StockClick;
  FWin.Content.Add(B);

  Lb := TUILabel.Create;
  Lb.Bounds := R(440, 392, 262, 34);
  Lb.Anchors := [akLeft, akRight, akBottom];
  Lb.Text := 'row 46, icon 32, zebra, hover';
  FWin.Content.Add(Lb);

  Fill;
  Say('click a row, Ctrl/Shift+click for the multi selection, TAKE to report');
end;

var
  Demo: TDemo;
begin
  Application.Initialize;
  Application.Title := '332_itemlist';
  Demo := TDemo.CreateNew(Application);
  Demo.Caption := 'Z UI 332  -  item list and picture';
  Demo.Show;
  Application.Run;
end.
