program _335_AppShell;

{
  Z UI demo 335 - a working application window, not a control sheet.

  Why this page exists
  --------------------
  A widget catalogue answers "what does a button look like".  A program answers
  "where does the user start, what do they search, what happens when they cancel
  an order".  This page is the second question: one window that behaves like a
  small back office, built only from the layer's own parts, so the answer to
  "can this UI ship an app" is visible instead of argued.

  What to click
  -------------
    the tabs            ORDERS / STOCK / SETTINGS switch the whole work area
    the search box      typing filters the table as you type (caption or code)
    a row               the panel on the right becomes that record, picture and
                        all; the CANCEL ORDER button arms itself
    SYNC (primary)      a toast confirms, the status bar counts again
    NEW (ghost)         appends a draft row and selects it
    CANCEL ORDER        arms a modal confirmation; nothing behind it reacts
                        until KEEP or CANCEL ORDER is chosen (Esc keeps it)
    SETTINGS            two toggles and one slider, i.e. a real preferences page

  The chrome is the application kit: TUITabStrip, TUISection, TUIStatusBar,
  TUIToast - the parts a window has that a control sheet does not.

  Shared keys: F1 theme, F2 GL/software, F3 glyph cache, F5 still, F6 skin.
}

{$MODE DELPHI}{$H+}

{ A GUI subsystem binary: the page is the only window, no console box behind it. }
{$APPTYPE GUI}

uses
  Interfaces, Forms, Controls, Graphics, Classes, SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core,
  Z.DrawEngine.UI.Widgets, Z.DrawEngine.UI.Window, Z.DrawEngine.UI.List,
  Z.DrawEngine.UI.Popup, Z.DrawEngine.UI.Combo, Z.DrawEngine.UI.Text,
  Z.DrawEngine.UI.Image, Z.DrawEngine.UI.App,
  ZUIDemo.Host;

type
  { One row of the table.  A record keeps the columns together, which is the
    difference between a demo and a screen someone has to maintain. }
  TOrder = record
    Code: string;
    Item: string;
    Qty: string;
    Price: string;
    State: string;
    Icon: string;
  end;

const
  { Content area of a 736x476 frame: the page is authored against these, and the
    anchors take it from there when the frame is resized. }
  CW = 720;
  CH = 440;

  ORDERS: array[0..9] of TOrder = (
    (Code: 'A-1042'; Item: 'Runed blade'; Qty: 'x1'; Price: '320 g'; State: 'packed'; Icon: 'sword.png'),
    (Code: 'A-1043'; Item: 'Bulwark shield'; Qty: 'x1'; Price: '260 g'; State: 'packed'; Icon: 'shield.png'),
    (Code: 'A-1051'; Item: 'Elixir of focus'; Qty: 'x3'; Price: '45 g'; State: 'queued'; Icon: 'potion.png'),
    (Code: 'A-1058'; Item: 'Sky shard'; Qty: 'x2'; Price: '180 g'; State: 'queued'; Icon: 'gem.png'),
    (Code: 'A-1063'; Item: 'Gold crown'; Qty: 'x1'; Price: '980 g'; State: 'hold'; Icon: 'coin.png'),
    (Code: 'A-1067'; Item: 'Field notes'; Qty: 'x4'; Price: '12 g'; State: 'shipped'; Icon: 'scroll.png'),
    (Code: 'A-1070'; Item: 'Vault key'; Qty: 'x1'; Price: '75 g'; State: 'shipped'; Icon: 'key.png'),
    (Code: 'A-1075'; Item: 'Oath ring'; Qty: 'x2'; Price: '140 g'; State: 'packed'; Icon: 'ring.png'),
    (Code: 'A-1081'; Item: 'Spare blade'; Qty: 'x1'; Price: '210 g'; State: 'queued'; Icon: 'sword.png'),
    (Code: 'A-1088'; Item: 'Iron shield'; Qty: 'x1'; Price: '190 g'; State: 'shipped'; Icon: 'shield.png'));

  STOCK: array[0..7] of TOrder = (
    (Code: 'SKU-01'; Item: 'Runed blade'; Qty: '12'; Price: '96 g'; State: 'in stock'; Icon: 'sword.png'),
    (Code: 'SKU-02'; Item: 'Bulwark shield'; Qty: '7'; Price: '88 g'; State: 'in stock'; Icon: 'shield.png'),
    (Code: 'SKU-03'; Item: 'Elixir of focus'; Qty: '64'; Price: '14 g'; State: 'in stock'; Icon: 'potion.png'),
    (Code: 'SKU-04'; Item: 'Sky shard'; Qty: '3'; Price: '72 g'; State: 'low'; Icon: 'gem.png'),
    (Code: 'SKU-05'; Item: 'Gold crown'; Qty: '1'; Price: '420 g'; State: 'low'; Icon: 'coin.png'),
    (Code: 'SKU-06'; Item: 'Field notes'; Qty: '120'; Price: '4 g'; State: 'in stock'; Icon: 'scroll.png'),
    (Code: 'SKU-07'; Item: 'Vault key'; Qty: '9'; Price: '30 g'; State: 'in stock'; Icon: 'key.png'),
    (Code: 'SKU-08'; Item: 'Oath ring'; Qty: '0'; Price: '56 g'; State: 'out'; Icon: 'ring.png'));

type
  TDemo = class(TZUIDemoForm)
  private
    FWin: TUIWindow;
    FTabs: TUITabStrip;
    FList: TUIList;
    FSearch: TUIEdit;
    FSection: TUISection;
    FStatus: TUIStatusBar;
    FToast: TUIToast;
    FInspBox: TUIGroupBox;
    FInspPic: TUIImage;
    FInspName: TUILabel;
    FInspCode: TUILabel;
    FInspMeta: TUILabel;
    FInspState: TUILabel;
    FBtnCancel: TUIButton;
    FBtnSync: TUIButton;
    FBtnNew: TUIButton;
    FSettings: TUIPanel;
    FTogAlerts: TUIToggle;
    FTogAuto: TUIToggle;
    FSlSpeed: TUISlider;
    FSlLabel: TUILabel;
    FDlg: TUIWindow;
    FCache: TUIImageCache;
    FPage: Integer;
    FDraft: Integer;
    FSelCode: string;
    procedure TabsChanged(Sender: TObject);
    procedure SearchChanged(Sender: TObject);
    procedure RowChanged(Sender: TObject);
    procedure SyncClick(Sender: TObject);
    procedure NewClick(Sender: TObject);
    procedure CancelClick(Sender: TObject);
    procedure DlgKeep(Sender: TObject);
    procedure DlgCancel(Sender: TObject);
    procedure SpeedChange(Sender: TObject);
    procedure FillTable;
    procedure ShowRecord(const Index: Integer);
    procedure UpdateCounts;
    procedure CloseDlg;
    function Media: string;
  protected
    procedure BuildScene; override;
    procedure PaintBackdrop(D: TDrawEngine); override;
    procedure ExtraKey(Key: Word; Shift: TShiftState; var Handled: Boolean); override;
  end;

function TDemo.Media: string;
begin
  { Media live next to the page, never at an absolute path. }
  Result := ExtractFilePath(ExpandFileName(ParamStr(0))) + '..\_335_AppShell\media\';
end;

procedure TDemo.UpdateCounts;
begin
  if FStatus = nil then
      Exit;
  FStatus.RightText := Format('%d of %d rows', [FList.FilteredCount, FList.Items.Count]);
end;

procedure TDemo.FillTable;
var
  I: Integer;
  O: TOrder;
begin
  FList.Items.BeginUpdate;
  FList.Details.BeginUpdate;
  FList.IconPaths.BeginUpdate;
  try
    FList.Items.Clear;
    FList.Details.Clear;
    FList.IconPaths.Clear;
    if FPage = 0 then
      begin
        for I := Low(ORDERS) to High(ORDERS) do
          begin
            O := ORDERS[I];
            FList.Items.Add(O.Item);
            FList.Details.Add(O.State + '   ' + O.Price);
            FList.IconPaths.Add(Media + O.Icon);
          end;
        FSection.Caption := 'ORDERS  /  pick a row to see the record';
        FStatus.Text := 'orders: search filters the table, CANCEL ORDER asks first';
      end
    else
      begin
        for I := Low(STOCK) to High(STOCK) do
          begin
            O := STOCK[I];
            FList.Items.Add(O.Item);
            FList.Details.Add(O.Qty + ' in bin   ' + O.Price);
            FList.IconPaths.Add(Media + O.Icon);
          end;
        FSection.Caption := 'STOCK  /  quantities per bin';
        FStatus.Text := 'stock: low rows are the ones a buyer chases';
      end;
  finally
    FList.Items.EndUpdate;
    FList.Details.EndUpdate;
    FList.IconPaths.EndUpdate;
  end;
  FList.ItemsChanged;
  FList.ItemIndex := 0;
  FSearch.Text := '';
  UpdateCounts;
  ShowRecord(0);
end;

procedure TDemo.ShowRecord(const Index: Integer);
var
  O: TOrder;
begin
  if (Index < 0) or (Index >= FList.Items.Count) then
    begin
      FSelCode := '';
      FInspName.Text := '-';
      FInspCode.Text := 'no record';
      FInspMeta.Text := '';
      FInspState.Text := '';
      FInspPic.PictureFile := '';
      FBtnCancel.Enabled := False;
      Exit;
    end;
  if FPage = 0 then
      O := ORDERS[Min(Index, High(ORDERS))]
  else
      O := STOCK[Min(Index, High(STOCK))];
  FSelCode := O.Code;
  FInspPic.PictureFile := Media + O.Icon;
  FInspName.Text := O.Item;
  FInspCode.Text := O.Code + '   ' + O.State;
  FInspMeta.Text := 'quantity ' + O.Qty + '      value ' + O.Price;
  FInspState.Text := 'warehouse B  /  shelf ' + IntToStr(3 + Index mod 4);
  { Cancelling only means something for an order, not for a stock line. }
  FBtnCancel.Enabled := FPage = 0;
  FBtnCancel.Kind := ubDanger;
end;

procedure TDemo.TabsChanged(Sender: TObject);
begin
  FPage := FTabs.TabIndex;
  FInspBox.Visible := FPage < 2;
  FList.Visible := FPage < 2;
  FSearch.Visible := FPage < 2;
  FSection.Visible := FPage < 2;
  FBtnSync.Visible := FPage < 2;
  FBtnNew.Visible := FPage < 2;
  FSettings.Visible := FPage = 2;
  if FPage = 2 then
    begin
      FStatus.Text := 'settings: preferences that outlive the window';
      FStatus.RightText := 'profile  default';
      Exit;
    end;
  FillTable;
end;

procedure TDemo.SearchChanged(Sender: TObject);
begin
  { Filtering is a list feature, not a rebuild: the data, the icons and the
    selection stay put, only the visible rows change. }
  FList.Filter := Trim(FSearch.Text);
  UpdateCounts;
  if FList.FilteredCount = 0 then
      FStatus.Text := 'nothing matches "' + FSearch.Text + '"'
  else
      FStatus.Text := Format('%d row(s) match "%s"', [FList.FilteredCount, FSearch.Text]);
end;

procedure TDemo.RowChanged(Sender: TObject);
begin
  ShowRecord(FList.ItemIndex);
  if FList.ItemIndex >= 0 then
      FStatus.Text := 'selected ' + FSelCode + '   -   CANCEL ORDER asks first';
end;

procedure TDemo.SyncClick(Sender: TObject);
begin
  FToast.Show('synced 3 warehouses in 0.4 s');
  FStatus.Text := 'sync finished - rows re-read from the shelf';
  UpdateCounts;
end;

procedure TDemo.NewClick(Sender: TObject);
begin
  Inc(FDraft);
  FList.Items.Add('Draft order ' + IntToStr(FDraft));
  FList.Details.Add('draft   -');
  FList.IconPaths.Add(Media + 'scroll.png');
  FList.ItemsChanged;
  FList.ItemIndex := FList.Items.Count - 1;
  FList.EnsureVisible(FList.ItemIndex);
  FToast.Show('draft ' + IntToStr(FDraft) + ' created');
  UpdateCounts;
end;

procedure TDemo.CloseDlg;
begin
  if FDlg = nil then
      Exit;
  FScene.PopModal;
  FDlg := nil;
end;

procedure TDemo.DlgKeep(Sender: TObject);
begin
  CloseDlg;
  FStatus.Text := 'kept ' + FSelCode + ' - nothing changed';
end;

procedure TDemo.DlgCancel(Sender: TObject);
var
  I: Integer;
begin
  CloseDlg;
  I := FList.ItemIndex;
  if I < 0 then
      Exit;
  FList.Items.Delete(I);
  if I < FList.Details.Count then
      FList.Details.Delete(I);
  if I < FList.IconPaths.Count then
      FList.IconPaths.Delete(I);
  FList.ItemsChanged;
  if FList.Items.Count > 0 then
      FList.ItemIndex := Min(I, FList.Items.Count - 1)
  else
      FList.ItemIndex := -1;
  ShowRecord(FList.ItemIndex);
  FToast.Show(FSelCode + ' cancelled');
  UpdateCounts;
end;

procedure TDemo.CancelClick(Sender: TObject);
var
  Lb: TUILabel;
  B: TUIButton;
  Msg: string;
begin
  if FSelCode = '' then
      Exit;
  { A destructive action asks first - that is the whole reason a modal stack
    exists, and it is the part control sheets never show. }
  Msg := 'Cancel ' + FSelCode + '?  The row leaves the table and the shelf count '
    + 'drops by one.';
  FDlg := NewWindow('CONFIRM  /  ' + FSelCode, 180, 168, 380, 176);
  FDlg.ShowClose := True;
  Lb := TUILabel.Create;
  Lb.Bounds := R(20, 14, 340, 58);
  Lb.Text := Msg;
  FDlg.Content.Add(Lb);
  B := TUIButton.Create;
  B.Caption := 'KEEP';
  B.Kind := ubGhost;
  B.Bounds := R(20, 104, 160, 34);
  B.OnClick := DlgKeep;
  FDlg.Content.Add(B);
  B := TUIButton.Create;
  B.Caption := 'CANCEL ORDER';
  B.Kind := ubDanger;
  B.Bounds := R(196, 104, 164, 34);
  B.OnClick := DlgCancel;
  FDlg.Content.Add(B);
  FScene.PushModal(FDlg);
  FStatus.Text := 'confirmation open: KEEP or CANCEL ORDER (Esc keeps it)';
end;

procedure TDemo.SpeedChange(Sender: TObject);
begin
  FSlLabel.Text := Format('refresh every %0.0f s', [FSlSpeed.Value]);
end;

procedure TDemo.ExtraKey(Key: Word; Shift: TShiftState; var Handled: Boolean);
begin
  Handled := False;
  if Key = 27 then { Esc }
    begin
      if FDlg <> nil then
        begin
          CloseDlg;
          FStatus.Text := 'confirmation dismissed with Esc - nothing changed';
          Handled := True;
        end;
    end;
end;

procedure TDemo.BuildScene;
var
  Lb: TUILabel;
  Sec: TUISection;
begin
  FCache := TUIImageCache.Create;

  FWin := NewWindow('WORKSPACE  /  orders, stock and settings in one window',
    12, 6, CW + 16, CH + 36);

  { --- top: navigation tabs, the thing that makes it an app and not a form --- }
  FTabs := TUITabStrip.Create;
  FTabs.Bounds := R(0, 0, CW, 34);
  FTabs.Anchors := [akLeft, akTop, akRight];
  FTabs.Items.Add('ORDERS');
  FTabs.Items.Add('STOCK');
  FTabs.Items.Add('SETTINGS');
  FTabs.ItemsChanged;
  FTabs.OnChange := TabsChanged;
  FWin.Content.Add(FTabs);

  { --- toolbar: search + the three actions with three different ranks --- }
  FSearch := TUIEdit.Create;
  FSearch.Bounds := R(0, 40, 300, 26);
  FSearch.Anchors := [akLeft, akTop];
  FSearch.Placeholder := 'search item or code';
  FSearch.OnChange := SearchChanged;
  FWin.Content.Add(FSearch);

  FBtnSync := TUIButton.Create;
  FBtnSync.Caption := 'SYNC';
  FBtnSync.Kind := ubPrimary;
  FBtnSync.Bounds := R(310, 40, 88, 26);
  FBtnSync.OnClick := SyncClick;
  FWin.Content.Add(FBtnSync);

  FBtnNew := TUIButton.Create;
  FBtnNew.Caption := 'NEW';
  FBtnNew.Kind := ubGhost;
  FBtnNew.Bounds := R(406, 40, 66, 26);
  FBtnNew.OnClick := NewClick;
  FWin.Content.Add(FBtnNew);

  FSection := TUISection.Create;
  FSection.Caption := 'ORDERS  /  pick a row to see the record';
  FSection.Bounds := R(0, 72, 460, 18);
  FSection.Anchors := [akLeft, akTop];
  FWin.Content.Add(FSection);

  { --- centre: the table.  Detail column on the right, icons on the left,
      filter wired to the search box. --- }
  FList := TUIList.Create;
  FList.Bounds := R(0, 94, 460, 260);
  FList.Anchors := [akLeft, akTop, akRight, akBottom];
  FList.RowHeight := 30;
  FList.AltRows := True;
  FList.IconCache := FCache;
  FList.ShowIcons := True;
  FList.IconSize := 18;
  FList.EmptyText := 'nothing matches - clear the search';
  FList.OnChange := RowChanged;
  FWin.Content.Add(FList);

  { --- right: the record panel, a card so it reads above the photo skin --- }
  FInspBox := TUIGroupBox.Create;
  FInspBox.Caption := 'SELECTED RECORD';
  FInspBox.Card := True;
  FInspBox.Bounds := R(480, 72, 240, 314);
  FInspBox.Anchors := [akRight, akTop, akBottom];
  FWin.Content.Add(FInspBox);

  FInspPic := TUIImage.Create;
  FInspPic.Bounds := R(20, 24, 100, 100);
  FInspPic.Fit := ifFit;
  FInspPic.Cache := FCache;
  FInspPic.ShowFrame := True;
  FInspPic.Placeholder := 'no record';
  FInspBox.Add(FInspPic);

  FInspName := TUILabel.Create;
  FInspName.Bounds := R(20, 134, 200, 22);
  FInspName.Text := '-';
  FInspBox.Add(FInspName);

  FInspCode := TUILabel.Create;
  FInspCode.Bounds := R(20, 158, 200, 18);
  FInspCode.Size := 12;
  FInspCode.Text := '';
  FInspBox.Add(FInspCode);

  FInspMeta := TUILabel.Create;
  FInspMeta.Bounds := R(20, 180, 200, 34);
  FInspMeta.Size := 12;
  FInspMeta.Text := '';
  FInspBox.Add(FInspMeta);

  FInspState := TUILabel.Create;
  FInspState.Bounds := R(20, 216, 200, 32);
  FInspState.Size := 12;
  FInspState.Text := '';
  FInspBox.Add(FInspState);

  FBtnCancel := TUIButton.Create;
  FBtnCancel.Caption := 'CANCEL ORDER';
  FBtnCancel.Kind := ubDanger;
  FBtnCancel.Bounds := R(20, 268, 200, 32);
  FBtnCancel.Anchors := [akLeft, akBottom, akRight];
  FBtnCancel.OnClick := CancelClick;
  FBtnCancel.Enabled := False;
  FInspBox.Add(FBtnCancel);

  { --- settings page: a preferences form, hidden until its tab is chosen --- }
  FSettings := TUIPanel.Create;
  FSettings.Bounds := R(0, 72, 720, 314);
  FSettings.Anchors := [akLeft, akTop, akRight, akBottom];
  FSettings.Visible := False;
  FWin.Content.Add(FSettings);

  Lb := TUILabel.Create;
  Sec := TUISection.Create;
  Sec.Caption := 'PREFERENCES';
  Sec.Bounds := R(0, 0, 460, 18);
  FSettings.Add(Sec);

  FTogAlerts := TUIToggle.Create;
  FTogAlerts.Caption := 'notify on low stock';
  FTogAlerts.Checked := True;
  FTogAlerts.Bounds := R(0, 30, 300, 26);
  FSettings.Add(FTogAlerts);

  FTogAuto := TUIToggle.Create;
  FTogAuto.Caption := 'auto-pack new orders';
  FTogAuto.Checked := False;
  FTogAuto.Bounds := R(0, 62, 300, 26);
  FSettings.Add(FTogAuto);

  Lb := TUILabel.Create;
  Sec := TUISection.Create;
  Sec.Caption := 'SYNC INTERVAL';
  Sec.Bounds := R(0, 104, 460, 18);
  FSettings.Add(Sec);

  FSlSpeed := TUISlider.Create;
  FSlSpeed.Min := 1;
  FSlSpeed.Max := 60;
  FSlSpeed.Value := 15;
  FSlSpeed.Bounds := R(0, 128, 460, 26);
  FSlSpeed.OnChange := SpeedChange;
  FSettings.Add(FSlSpeed);

  FSlLabel := TUILabel.Create;
  FSlLabel.Bounds := R(0, 158, 460, 18);
  FSlLabel.Size := 12;
  FSlLabel.Text := 'refresh every 15 s';
  FSettings.Add(FSlLabel);

  Lb := TUILabel.Create;
  Lb.Bounds := R(0, 196, 560, 60);
  Lb.Size := 12;
  Lb.Text := 'These are the settings a person actually changes: what to be told ' +
    'about, what to automate, and how often to re-read the shelf.';
  FSettings.Add(Lb);

  { --- bottom: the status bar, and a toast that sits above it --- }
  FStatus := TUIStatusBar.Create;
  FStatus.Bounds := R(0, CH - 26, CW, 26);
  FStatus.Anchors := [akLeft, akBottom, akRight];
  FStatus.Text := 'loading';
  FWin.Content.Add(FStatus);

  FToast := TUIToast.Create;
  FToast.Bounds := R(230, CH - 74, 260, 30);
  FToast.Anchors := [akLeft, akBottom];
  FWin.Content.Add(FToast);

  FillTable;
  Say('tabs switch the work area, search filters the table, CANCEL ORDER asks first');
end;

procedure TDemo.PaintBackdrop(D: TDrawEngine);
begin
  { The page keeps the host's grid: the window is the app, the page is the desk.
    Nothing to add here, but the override documents that the backdrop is still
    the host's job even on a page with a full-bleed window. }
  inherited PaintBackdrop(D);
end;

var
  Demo: TDemo;
begin
  Application.Initialize;
  Application.Title := '335_appshell';
  Demo := TDemo.CreateNew(Application);
  Demo.Caption := 'Z UI 335  -  application shell';
  Demo.Show;
  Application.Run;
end.
