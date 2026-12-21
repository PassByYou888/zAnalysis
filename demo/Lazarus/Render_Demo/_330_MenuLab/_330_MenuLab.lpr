program _330_MenuLab;

{
  Z UI demo 274 - menu bar, context menu, submenu, hint bubble.

  What to click
  -------------
    FILE / EDIT / VIEW   the bar opens the menu under the title; while it is
                         open, Left/Right walks the titles and Esc closes it
    a row                it reports itself in the status line; items with a
                         tick or a shortcut show both
    BENCHMARKS >         a submenu opens to the right of its row
    right click          anywhere in the view: a context menu opens at the
                         cursor, on top of the modal stack (nothing behind it
                         reacts until it closes)
    hover a toolbar knob for a moment: the hint bubble appears after its delay

  Shared keys: F1 theme, F2 GL/software, F3 glyph cache, F5 still.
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
    FBar: TUIMenuBar;
    FFile, FEdit, FViewM, FBench, FSub: TUIMenu;
    FCtx: TUIMenu;
    FLog: TUIList;
    FDepth: TUILabel;
    FCombo: TUICombo;
    procedure Pick(Sender: TObject);
    procedure BenchItem(Sender: TObject);
    procedure ToggleTick(Sender: TObject);
    procedure BuildMenus;
  protected
    procedure BuildScene; override;
    procedure ExtraPointerDown(Button: TMouseButton; X, Y: Integer;
      var Handled: Boolean); override;
  end;

procedure TDemo.Pick(Sender: TObject);
var
  It: TUIMenuItem;
  S: string;
begin
  S := 'command';
  if Sender is TUIMenuItem then
    begin
      It := TUIMenuItem(Sender);
      S := It.Caption;
      if It.Shortcut <> '' then
          S := S + '   [' + It.Shortcut + ']';
    end;
  FLog.Items.Add(S);
  if FLog.Items.Count > 200 then
      FLog.Items.Delete(0);
  FLog.ItemIndex := FLog.Items.Count - 1;
  Say('menu picked: ' + S);
  FView.InvalidateGL;
end;

procedure TDemo.BenchItem(Sender: TObject);
begin
  FLog.Items.Add('benchmarks > ' + TUIMenuItem(Sender).Caption);
  FLog.ItemIndex := FLog.Items.Count - 1;
  Say('submenu picked - the parent menu and the submenu both closed');
  FView.InvalidateGL;
end;

procedure TDemo.ToggleTick(Sender: TObject);
var
  It: TUIMenuItem;
begin
  It := TUIMenuItem(Sender);
  It.Checked := not It.Checked;
  Say(Format('"%s" is now %s - note the tick on the left of its row',
    [It.Caption, BoolToStr(It.Checked, 'on', 'off')]));
  FView.InvalidateGL;
end;

procedure TDemo.BuildMenus;
begin
  FFile := TUIMenu.Create;
  FEdit := TUIMenu.Create;
  FViewM := TUIMenu.Create;
  FSub := TUIMenu.Create;
  FBench := TUIMenu.Create;
  FCtx := TUIMenu.Create;

  { FILE }
  FFile.AddItem('new scene', Pick).Shortcut := 'Ctrl+N';
  FFile.AddItem('open project', Pick).Shortcut := 'Ctrl+O';
  FFile.AddSeparator;
  FFile.AddItem('save', Pick).Shortcut := 'Ctrl+S';
  FFile.AddItem('save as', Pick).Shortcut := 'Ctrl+Shift+S';
  FFile.AddSeparator;
  FFile.AddItem('the disabled row', Pick).Enabled := False;
  FFile.AddSeparator;
  FFile.AddItem('quit demo', Pick).Shortcut := 'Alt+F4';

  { EDIT with a tick that flips }
  FEdit.AddItem('undo', Pick).Shortcut := 'Ctrl+Z';
  FEdit.AddItem('redo', Pick).Shortcut := 'Ctrl+Y';
  FEdit.AddSeparator;
  FEdit.AddItem('snap to grid', ToggleTick).Checked := True;
  FEdit.AddItem('show rulers', ToggleTick);
  FEdit.AddSeparator;
  FEdit.AddItem('preferences', Pick).Shortcut := 'Ctrl+,';
  FEdit.MinWidth := 210;

  { VIEW with a submenu }
  FSub.AddItem('frame time', BenchItem);
  FSub.AddItem('draw calls', BenchItem);
  FSub.AddItem('glyph builds', BenchItem);
  FViewM.AddItem('zoom in', Pick).Shortcut := '+';
  FViewM.AddItem('zoom out', Pick).Shortcut := '-';
  FViewM.AddSeparator;
  FViewM.AddSubItem('benchmarks', FSub);
  FViewM.AddItem('full screen', Pick).Shortcut := 'F11';

  { the context menu }
  FCtx.AddItem('copy', Pick).Shortcut := 'Ctrl+C';
  FCtx.AddItem('paste', Pick).Shortcut := 'Ctrl+V';
  FCtx.AddSeparator;
  FCtx.AddSubItem('benchmarks', FBench);
  FBench.AddItem('frame time', BenchItem);
  FBench.AddItem('draw calls', BenchItem);
  FCtx.AddItem('inspect', Pick).Shortcut := 'F12';

  FBar.AddMenu('FILE', FFile);
  FBar.AddMenu('EDIT', FEdit);
  FBar.AddMenu('VIEW', FViewM);
end;

procedure TDemo.BuildScene;
var
  Lb: TUILabel;
  B: TUIButton;
  i: Integer;
begin
  FWin := NewWindow('MENUS  /  bar, context, submenu, hint', 20, 12, 700, 400);

  FBar := TUIMenuBar.Create;
  FBar.Bounds := R(0, 0, 660, 26);
  FWin.Content.Add(FBar);
  BuildMenus;

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 34, 620, 18);
  Lb.Text := 'Right click anywhere for a context menu; hover a knob for its hint.';
  FWin.Content.Add(Lb);

  B := TUIButton.Create;
  B.Caption := 'APPLY';
  B.Bounds := R(16, 58, 110, 32);
  B.Hint := 'Applies the current settings to the scene; nothing is saved.';
  B.OnClick := Pick;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'REVERT';
  B.Bounds := R(134, 58, 110, 32);
  B.Hint := 'Throws the pending changes away and reloads from disk.';
  B.OnClick := Pick;
  FWin.Content.Add(B);

  FCombo := TUICombo.Create;
  FCombo.Bounds := R(252, 58, 190, 32);
  for i := 1 to 4 do
      FCombo.Items.Add(Format('preset %d', [i]));
  FCombo.ItemIndex := 0;
  FCombo.ItemsChanged;
  FCombo.Hint := 'Four presets. The drop is a menu, so it sits on the modal stack too.';
  FCombo.OnChange := Pick;
  FWin.Content.Add(FCombo);

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 100, 620, 18);
  Lb.Text := 'picked commands';
  FWin.Content.Add(Lb);

  FLog := TUIList.Create;
  FLog.Bounds := R(16, 120, 644, 210);
  FLog.ShowScrollbar := True;
  FLog.ShowFrame := True;
  for i := 1 to 12 do
      FLog.Items.Add('row ' + Pad2(i) + '  idle');
  FWin.Content.Add(FLog);

  FDepth := TUILabel.Create;
  FDepth.Bounds := R(16, 338, 620, 18);
  FDepth.Text := 'modal depth 0';
  FDepth.Size := 12;
  FDepth.Color := FScene.Theme.Muted;
  FWin.Content.Add(FDepth);

  Say('click a title, walk it with Left/Right, right click for the context menu');
end;

procedure TDemo.ExtraPointerDown(Button: TMouseButton; X, Y: Integer;
  var Handled: Boolean);
begin
  Handled := False;
  if Button <> mbRight then
      Exit;
  FCtx.Popup(FScene, X, Y);
  FDepth.Text := Format('context menu at %d, %d   modal depth %d',
    [X, Y, FScene.ModalCount]);
  Say(Format('context menu opened at %d, %d (Esc or a click outside closes it)', [X, Y]));
  Handled := True;
end;

var
  Demo: TDemo;
begin
  Application.Initialize;
  Application.Title := '330_menulab';
  Demo := TDemo.CreateNew(Application);
  Demo.Caption := 'Z UI 330  -  menus';
  Demo.Show;
  Application.Run;
end.
