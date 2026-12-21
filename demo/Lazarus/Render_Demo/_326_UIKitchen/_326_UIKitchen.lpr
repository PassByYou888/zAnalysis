program _326_UIKitchen;

{
  Z UI demo 270 - the control set on one page.

  What to click
  -------------
    APPLY / RESET      two buttons, each answers in the status line
    Live update        toggle (space or click)
    the text field     type; caret, selection, Ctrl+A/C/X/V all work
    the three radios   one group, arrow keys move the selection
    ACCURACY / slider  drag it: the progress bar below follows
    the list           click a row, wheel scrolls, arrows move
    the drop-down      opens a menu; picking one answers in the status line

  Shared keys: F1 theme, F2 GL/software, F3 glyph cache, F5 still, Tab focus.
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
  ZUIDemo.Host;

{ The Z Format() drops a leading zero flag, so pad by hand when two
  digits of row numbering are wanted. }
function Pad2(N: Integer): string;
begin
  Result := IntToStr(N);
  if Length(Result) < 2 then
      Result := '0' + Result;
end;

type
  TDemo = class(TZUIDemoForm)
  private
    FWin: TUIWindow;
    FTog: TUIToggle;
    FEdit: TUIEdit;
    FGroup: TUIRadioGroup;
    FSlider: TUISlider;
    FProg: TUIProgress;
    FList: TUIList;
    FCombo: TUICombo;
    FCount: Integer;
    procedure ApplyClick(Sender: TObject);
    procedure ResetClick(Sender: TObject);
    procedure TogChange(Sender: TObject);
    procedure EditChange(Sender: TObject);
    procedure GroupChange(Sender: TObject);
    procedure SlideChange(Sender: TObject);
    procedure ListChange(Sender: TObject);
    procedure ComboChange(Sender: TObject);
  protected
    procedure BuildScene; override;
  end;

procedure TDemo.ApplyClick(Sender: TObject);
begin
  Inc(FCount);
  Say(Format('APPLY pressed %d times - the button only knows OnClick', [FCount]));
end;

procedure TDemo.ResetClick(Sender: TObject);
begin
  FCount := 0;
  FEdit.Text := '';
  FSlider.Value := 40;
  FProg.Value := 40;
  FGroup.ItemIndex := 0;
  FList.ItemIndex := 0;
  FTog.Checked := True;
  Say('RESET - every control back to its default');
end;

procedure TDemo.TogChange(Sender: TObject);
begin
  if FTog.Checked then
      Say('Live update ON')
  else
      Say('Live update OFF');
end;

procedure TDemo.EditChange(Sender: TObject);
begin
  Say(Format('field: %d chars, caret at %d', [Length(FEdit.Text), FEdit.CaretPos]));
end;

procedure TDemo.GroupChange(Sender: TObject);
begin
  Say(Format('radio %d selected', [FGroup.ItemIndex]));
end;

procedure TDemo.SlideChange(Sender: TObject);
begin
  FProg.Value := FSlider.Value;
  Say(Format('slider %.0f / %.0f', [FSlider.Value, FSlider.Max]));
end;

procedure TDemo.ListChange(Sender: TObject);
begin
  if (FList.ItemIndex >= 0) and (FList.ItemIndex < FList.Items.Count) then
      Say('list row ' + IntToStr(FList.ItemIndex) + ': ' + FList.Items[FList.ItemIndex]);
end;

procedure TDemo.ComboChange(Sender: TObject);
begin
  if (FCombo.ItemIndex >= 0) and (FCombo.ItemIndex < FCombo.Items.Count) then
      Say('drop-down picked: ' + FCombo.Items[FCombo.ItemIndex]);
end;

procedure TDemo.BuildScene;
var
  Lb: TUILabel;
  B: TUIButton;
  Acc: TUIGroupBox;
  I: Integer;
begin
  FWin := NewWindow('UI KITCHEN  /  every control the layer ships', 20, 8, 720, 462);
  { The page stretches with the window: this window was designed with right
    anchored children (the list, the caption and the combo all name akRight),
    so letting it follow the client area is what those anchors were written
    for.  A smaller window still shows the same layout, only tighter. }
  FWin.Anchors := [akLeft, akTop, akRight, akBottom];

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 8, 690, 20);
  Lb.Text := 'Tab walks focus, Enter activates, Esc closes a menu, F1 theme, F3 cache.';
  FWin.Content.Add(Lb);

  B := TUIButton.Create;
  B.Caption := 'APPLY';
  B.Bounds := R(16, 34, 110, 34);
  B.OnClick := ApplyClick;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'RESET';
  B.Bounds := R(136, 34, 110, 34);
  B.OnClick := ResetClick;
  FWin.Content.Add(B);

  FTog := TUIToggle.Create;
  FTog.Caption := 'Live update';
  FTog.Checked := True;
  FTog.Bounds := R(268, 40, 170, 24);
  FTog.OnChange := TogChange;
  FWin.Content.Add(FTog);

  FEdit := TUIEdit.Create;
  FEdit.Placeholder := 'type here: caret, selection, Ctrl+A / C / X / V';
  FEdit.Text := 'Z UI';
  FEdit.Bounds := R(16, 80, 420, 34);
  FEdit.OnChange := EditChange;
  FWin.Content.Add(FEdit);

  FGroup := TUIRadioGroup.Create;
  FGroup.Bounds := R(16, 126, 420, 108);
  FGroup.OnChange := GroupChange;
  FWin.Content.Add(FGroup);
  FGroup.AddItem('Crisp   - sample the glyph as authored');
  FGroup.AddItem('Smooth  - resample to the target size');
  FGroup.AddItem('Mono    - fixed advance, for tables');
  FGroup.ItemIndex := 0;

  Acc := TUIGroupBox.Create;
  Acc.Caption := 'ACCURACY';
  Acc.Bounds := R(16, 244, 420, 140);
  FWin.Content.Add(Acc);

  FSlider := TUISlider.Create;
  FSlider.Bounds := R(14, 26, 386, 40);
  FSlider.Min := 0;
  FSlider.Max := 100;
  FSlider.Value := 40;
  FSlider.OnChange := SlideChange;
  Acc.Add(FSlider);

  FProg := TUIProgress.Create;
  FProg.Bounds := R(14, 76, 386, 24);
  FProg.ShowText := True;
  FProg.Value := 40;
  Acc.Add(FProg);

  FList := TUIList.Create;
  FList.Bounds := R(452, 34, 236, 300);
  { the right column follows the frame: pull the grip and the list, its caption
    and the drop-down all keep their right edge and grow or shrink with it }
  { The list fills the right column: bottom as well as right, because at the
    design size it already ends a few pixels above the status line. }
  FList.Anchors := [akLeft, akTop, akRight, akBottom];
  FList.OnChange := ListChange;
  FWin.Content.Add(FList);
  for I := 0 to 15 do
      FList.Items.Add('row ' + Pad2(I) + ' - virtual');
  FList.ItemIndex := 0;

  Lb := TUILabel.Create;
  Lb.Bounds := R(452, 340, 236, 20);
  Lb.Text := 'drop-down';
  { The caption and the combo keep their height and travel with the bottom edge; the list above them is the one that stretches. }
  Lb.Anchors := [akLeft, akRight, akBottom];
  FWin.Content.Add(Lb);

  FCombo := TUICombo.Create;
  FCombo.Bounds := R(452, 362, 236, 34);
  FCombo.Anchors := [akLeft, akRight, akBottom];
  FCombo.OnChange := ComboChange;
  FWin.Content.Add(FCombo);
  FCombo.Items.Add('Crisp glyphs');
  FCombo.Items.Add('Smooth glyphs');
  FCombo.Items.Add('Mono advance');
  FCombo.ItemsChanged;
  FCombo.ItemIndex := 0;

  Say('click APPLY, drag the slider, click a row, open the drop-down, F1/F2/F3');
end;

var
  Demo: TDemo;
begin
  Application.Initialize;
  Application.Title := '326_uikitchen';
  Demo := TDemo.CreateNew(Application);
  Demo.Caption := 'Z UI 326  -  control set';
  Demo.Show;
  Application.Run;
end.

