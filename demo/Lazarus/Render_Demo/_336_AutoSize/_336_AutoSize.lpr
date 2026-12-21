program _336_AutoSize;

{
  Z UI demo 336 - a frame that measures itself, and captions that end in "...".

  Why this page exists
  --------------------
  Two things every real window has and a control sheet never shows:

  1. Auto size.  A dialog is not authored at a fixed 380x176; it is authored as
     "whatever these controls need".  TUIWindow.AutoSize makes the frame take the
     union of its content on every layout change, and AutoFitMinWidth / MinHeight
     / MaxWidth / MaxHeight say how far that answer may go.  Without the band a
     dialog with one word collapses to a stamp and a log grows past the page.

  2. Ellipsis.  A caption wider than its box must end in "...", not be sawn off
     mid-glyph by the clip.  Every control in the layer fits its own text - label,
     button, tab, section, status bar, toast, list row, list detail - and a multi
     line label fits each line separately.

  What to click
  -------------
    ADD ROW            the right hand frame grows by one row, by itself
    WIDE ROW           the longest row; the frame stops at its 330 px ceiling and
                       the row's own caption ends in "..." instead of being cut
    REMOVE             drops the last row; the frame shrinks back
    AUTO ON / OFF      with auto off the frame keeps its size while rows are
                       added - that is the bug this feature removes; turn it back
                       on and the frame catches up in one step
    the slider         widens the long label on the left 120 -> 330 px; watch the
                       "..." appear and disappear
    RESTOCK THE ...    a caption far wider than its button, still readable

  Keys: F9 add a row, F10 wide row, F8 remove, F7 auto size on/off.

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
  { One row of the auto sized frame: the caption plus the width the page would
    like it to have.  The band may refuse that width, and then the caption is the
    thing that bends - by ellipsis, never by clipping. }
  TRowKind = record
    Text: string;
    WantW: Integer;
  end;

const
  BAND_MIN_W = 300;
  BAND_MAX_W = 330;
  BAND_MIN_H = 150;
  BAND_MAX_H = 330;
  MAX_ROWS = 9;

  KINDS: array[0..3] of TRowKind = (
    (Text: 'Runed blade'; WantW: 120),
    (Text: 'Bulwark shield, +18 frost'; WantW: 200),
    (Text: 'Elixir of focus (batch 12)'; WantW: 260),
    (Text: 'Field notes, warehouse B / shelf 3 / case 7'; WantW: 340));

  WIDE_TEXT = 'Spare blade, oath ring, vault key, gold crown, sky shard - all '
    + 'reserved for the same shipment';

type
  TDemo = class(TZUIDemoForm)
  private
    FWin: TUIWindow;
    FChild: TUIWindow;
    FL1: TUILabel;
    FL2: TUILabel;
    FL3: TUILabel;
    FSizeLbl: TUILabel;
    FSlider: TUISlider;
    FReadout: TUILabel;
    FBtnCaption: TUIButton;
    FLongList: TUIList;
    FBtnAdd: TUIButton;
    FBtnWide: TUIButton;
    FBtnDel: TUIButton;
    FBtnAuto: TUIButton;
    FRows: array[0..MAX_ROWS - 1] of TUILabel;
    FRowW: array[0..MAX_ROWS - 1] of Integer;
    FRowN: Integer;
    FKind: Integer;
    procedure BuildFixedWindow;
    procedure BuildAutoWindow;
    procedure SizeChanged(Sender: TObject);
    procedure CaptionClick(Sender: TObject);
    procedure AddClick(Sender: TObject);
    procedure WideClick(Sender: TObject);
    procedure DelClick(Sender: TObject);
    procedure AutoClick(Sender: TObject);
    procedure LayoutRows;
    procedure UpdateReadout;
    procedure DropRow;
  protected
    procedure BuildScene; override;
    procedure PaintBackdrop(D: TDrawEngine); override;
    { Keyboard twins for the four buttons: a page driven by a mouse only is half
      a page, and it also lets a batch prove the fit without aiming at pixels. }
    procedure ExtraKey(Key: Word; Shift: TShiftState; var Handled: Boolean); override;
  end;

procedure TDemo.UpdateReadout;
var
  ClampNote: string;
begin
  if FReadout = nil then
      Exit;
  ClampNote := '';
  if FChild.Width >= BAND_MAX_W - 2 then
      ClampNote := '   [width at the ceiling]'
  else if FChild.Height >= BAND_MAX_H - 2 then
      ClampNote := '   [height at the ceiling]';
  FReadout.Text := Format('frame %0.0f x %0.0f    band %d-%d, %d-%d%s',
    [FChild.Width, FChild.Height, BAND_MIN_W, BAND_MAX_W, BAND_MIN_H,
     BAND_MAX_H, ClampNote]);
end;

procedure TDemo.LayoutRows;
var
  I, W, BandW: Integer;
begin
  { A row never asks for more than the band allows.  That is the whole point of
    having a ceiling: the frame stops, and the caption - not the frame - gives
    way, which it does with an ellipsis. }
  BandW := BAND_MAX_W - 32;
  for I := 0 to FRowN - 1 do
    begin
      W := FRowW[I];
      if W > BandW then
          W := BandW;
      FRows[I].Bounds := R(16, 44 + I * 24, W, 20);
    end;
end;

procedure TDemo.DropRow;
begin
  if FRowN <= 0 then
      Exit;
  Dec(FRowN);
  FreeAndNil(FRows[FRowN]);
end;

procedure TDemo.CaptionClick(Sender: TObject);
begin
  Say('the caption is fitted to 170 px; the button itself never grows');
end;

procedure TDemo.SizeChanged(Sender: TObject);
begin
  { The label the slider resizes is the demonstration: same string, narrower box,
    and the tail becomes an ellipsis instead of disappearing under the clip. }
  FL2.Bounds := R(16, 86, Round(FSlider.Value), 22);
  FSizeLbl.Text := Format('box %0.0f px   (drag the slider, the tail is fitted)', [FSlider.Value]);
end;

procedure TDemo.AddClick(Sender: TObject);
var
  Lb: TUILabel;
begin
  if FRowN >= MAX_ROWS then
    begin
      Say('the frame is full - REMOVE a row first');
      Exit;
    end;
  Lb := TUILabel.Create;
  Lb.Text := KINDS[FKind].Text;
  FRowW[FRowN] := KINDS[FKind].WantW;
  Lb.Size := 13;
  Lb.Bounds := R(16, 44 + FRowN * 24, KINDS[FKind].WantW, 20);
  FChild.Content.Add(Lb);
  FRows[FRowN] := Lb;
  Inc(FRowN);
  FKind := (FKind + 1) mod Length(KINDS);
  LayoutRows;
  if FChild.AutoSize then
      FChild.FitToContent;
  UpdateReadout;
  Say(Format('row %d added - the frame answered on its own', [FRowN]));
end;

procedure TDemo.WideClick(Sender: TObject);
var
  Lb: TUILabel;
begin
  if FRowN >= MAX_ROWS then
    begin
      Say('the frame is full - REMOVE a row first');
      Exit;
    end;
  Lb := TUILabel.Create;
  Lb.Text := WIDE_TEXT;
  FRowW[FRowN] := 420;
  Lb.Size := 13;
  Lb.Bounds := R(16, 44 + FRowN * 24, 420, 20);
  FChild.Content.Add(Lb);
  FRows[FRowN] := Lb;
  Inc(FRowN);
  LayoutRows;
  if FChild.AutoSize then
      FChild.FitToContent;
  UpdateReadout;
  Say(Format('wide row: it wants 420 px, the band stops the frame at %d', [BAND_MAX_W]));
end;

procedure TDemo.DelClick(Sender: TObject);
begin
  DropRow;
  if FChild.AutoSize then
      FChild.FitToContent;
  UpdateReadout;
  Say(Format('%d row(s) left - the frame shrank with them', [FRowN]));
end;

procedure TDemo.AutoClick(Sender: TObject);
begin
  FChild.AutoSize := not FChild.AutoSize;
  if FChild.AutoSize then
    begin
      FChild.FitToContent;
      FBtnAuto.Caption := 'AUTO ON';
    end
  else
      FBtnAuto.Caption := 'AUTO OFF';
  UpdateReadout;
  if FChild.AutoSize then
      Say('auto size on: the frame is the content')
  else
      Say('auto size off: rows are added but the frame stays - the old behaviour');
end;

procedure TDemo.BuildFixedWindow;
var
  Lb: TUILabel;
  Sec: TUISection;
begin
  FWin := NewWindow('ELLIPSIS  /  a caption never gets sawn off', 8, 6, 396, 476);

  Sec := TUISection.Create;
  Sec.Caption := 'ELLIPSIS';
  Sec.Bounds := R(16, 8, 340, 18);
  FWin.Content.Add(Sec);

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 26, 364, 32);
  Lb.Size := 12;
  Lb.Color := Scene.Theme.Muted;
  Lb.Text := 'Every caption is fitted to its box:' + #10
    + 'too long and the tail becomes "...", never a cut glyph.';
  FWin.Content.Add(Lb);

  FL1 := TUILabel.Create;
  FL1.Bounds := R(16, 60, 270, 22);
  { The last three characters are Chinese, written as explicit UTF-8 bytes on
    purpose: the layer measures and fits utf8 strings, and a source file's own
    encoding must not decide whether they are right.  U+4E2D U+6587 (zhong wen)
    is E4 B8 AD E6 96 87. }
  FL1.Text := 'Runed blade, bulwark shield, elixir of focus - ' +
    #$E4#$B8#$AD#$E6#$96#$87;
  FWin.Content.Add(FL1);

  FL2 := TUILabel.Create;
  FL2.Bounds := R(16, 86, 270, 22);
  FL2.Text := 'The quick brown fox jumps over the lazy dog, twice';
  FWin.Content.Add(FL2);

  FSizeLbl := TUILabel.Create;
  FSizeLbl.Bounds := R(16, 110, 364, 18);
  FSizeLbl.Size := 12;
  FSizeLbl.Color := Scene.Theme.Muted;
  FSizeLbl.Text := 'box 270 px   (drag the slider, the tail is fitted)';
  FWin.Content.Add(FSizeLbl);

  FSlider := TUISlider.Create;
  FSlider.Min := 120;
  FSlider.Max := 330;
  FSlider.Value := 270;
  FSlider.Bounds := R(16, 130, 340, 26);
  FSlider.OnChange := SizeChanged;
  FWin.Content.Add(FSlider);

  { A break in the caption: each line is fitted on its own, so only the long one
    ends in an ellipsis and the short ones stay exactly as written. }
  FL3 := TUILabel.Create;
  FL3.Bounds := R(16, 162, 270, 60);
  FL3.Size := 12;
  FL3.Text := 'first line stays short' + #10
    + 'the second line is the long one and it has to end in an ellipsis' + #10
    + 'third line';
  FWin.Content.Add(FL3);

  { Same button class, a caption wider than the button: it ends in "...", and the
    click still lands on the whole box. }
  FBtnCaption := TUIButton.Create;
  FBtnCaption.Caption := 'RESTOCK THE WHOLE WAREHOUSE';
  FBtnCaption.Bounds := R(16, 226, 170, 32);
  FBtnCaption.OnClick := CaptionClick;
  FWin.Content.Add(FBtnCaption);

  Sec := TUISection.Create;
  Sec.Caption := 'ROWS IN A NARROW LIST';
  Sec.Bounds := R(16, 264, 340, 18);
  FWin.Content.Add(Sec);

  FLongList := TUIList.Create;
  FLongList.Bounds := R(16, 284, 340, 58);
  FLongList.RowHeight := 21;
  FLongList.Items.Add('Bulwark shield, +18 frost');
  FLongList.Items.Add('Field notes / warehouse B / shelf 3');
  FLongList.Items.Add('Elixir of focus (batch 12)');
  FLongList.ItemsChanged;
  FLongList.ItemIndex := 0;
  FWin.Content.Add(FLongList);

  FBtnAdd := TUIButton.Create;
  FBtnAdd.Caption := 'ADD ROW';
  FBtnAdd.Kind := ubPrimary;
  FBtnAdd.Bounds := R(16, 348, 172, 30);
  FBtnAdd.OnClick := AddClick;
  FWin.Content.Add(FBtnAdd);

  FBtnWide := TUIButton.Create;
  FBtnWide.Caption := 'WIDE ROW';
  FBtnWide.Bounds := R(196, 348, 168, 30);
  FBtnWide.OnClick := WideClick;
  FWin.Content.Add(FBtnWide);

  FBtnDel := TUIButton.Create;
  FBtnDel.Caption := 'REMOVE';
  FBtnDel.Kind := ubGhost;
  FBtnDel.Bounds := R(16, 382, 172, 30);
  FBtnDel.OnClick := DelClick;
  FWin.Content.Add(FBtnDel);

  FBtnAuto := TUIButton.Create;
  FBtnAuto.Caption := 'AUTO ON';
  FBtnAuto.Kind := ubGhost;
  FBtnAuto.Bounds := R(196, 382, 168, 30);
  FBtnAuto.OnClick := AutoClick;
  FWin.Content.Add(FBtnAuto);

  FReadout := TUILabel.Create;
  FReadout.Bounds := R(16, 418, 364, 18);
  FReadout.Size := 12;
  FReadout.Color := Scene.Theme.Accent;
  FReadout.Text := 'frame -';
  FWin.Content.Add(FReadout);
end;

procedure TDemo.BuildAutoWindow;
var
  Sec: TUISection;
begin
  { The frame nobody sizes by hand: start it at the floor of its band and let the
    content push it from there. }
  FChild := NewWindow('AUTO SIZE', 412, 60, BAND_MIN_W, BAND_MIN_H);
  FChild.AutoFitMinWidth := BAND_MIN_W;
  FChild.AutoFitMinHeight := BAND_MIN_H;
  FChild.AutoFitMaxWidth := BAND_MAX_W;
  FChild.AutoFitMaxHeight := BAND_MAX_H;
  FChild.ShowClose := False;
  FChild.Resizable := False;

  Sec := TUISection.Create;
  Sec.Caption := 'ROWS';
  Sec.Bounds := R(16, 12, 240, 18);
  FChild.Content.Add(Sec);

  FChild.AutoSize := True;
  FChild.FitToContent;
  UpdateReadout;
end;

procedure TDemo.BuildScene;
var
  I: Integer;
begin
  BuildFixedWindow;
  BuildAutoWindow;
  { Open with two rows in it.  An empty auto-size frame is honest but it reads as
    broken; two rows show at a glance what the frame is for. }
  for I := 1 to 2 do
      AddClick(nil);
  Say('ADD ROW grows the right frame; the slider shows the ellipsis come and go');
end;

procedure TDemo.ExtraKey(Key: Word; Shift: TShiftState; var Handled: Boolean);
begin
  Handled := False;
  case Key of
    120: begin AddClick(nil); Handled := True; end;          { F9  }
    121: begin WideClick(nil); Handled := True; end;         { F10 }
    119: begin DelClick(nil); Handled := True; end;          { F8  }
    118: begin AutoClick(nil); Handled := True; end;         { F7  }
  end;
end;

procedure TDemo.PaintBackdrop(D: TDrawEngine);
begin
  inherited PaintBackdrop(D);
end;

var
  Demo: TDemo;
begin
  Application.Initialize;
  Application.Title := '336_autosize';
  Demo := TDemo.CreateNew(Application);
  Demo.Caption := 'Z UI 336  -  auto size and ellipsis';
  Demo.Show;
  Application.Run;
end.
