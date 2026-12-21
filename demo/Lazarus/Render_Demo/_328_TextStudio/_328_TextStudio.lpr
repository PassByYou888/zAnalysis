program _328_TextStudio;

{
  Z UI demo 272 - typography, editing and the glyph cache.

  What to click
  -------------
    the edit box        type, click to place the caret, drag a selection,
                        Ctrl+C / Ctrl+V, Home/End, arrows
    the size slider     rebuilds the specimen column at 12 .. 40 px
    the accent toggle   switches the specimen colour between ink and accent
    F3                  glyph cache on/off: same pixels, fewer glyph builds
                        (the counter is printed in the status line)

  On startup the program prints the measured ink box of every specimen, so the
  text metrics can be checked without looking at the picture.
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

const
  Samples: array[0..3] of string =
    ('Hamburg 0123  gyp', 'The quick brown fox jumps', 'Z DrawEngine UI', 'Wg');

type
  TDemo = class(TZUIDemoForm)
  private
    FWin: TUIWindow;
    FEdit: TUIEdit;
    FLive: TUILabel;
    FLabels: array[0..3] of TUILabel;
    FMetrics: array[0..3] of TUILabel;
    FSize: TUISlider;
    FAccent: TUIToggle;
    fSizeNow: Integer;
    procedure EditChanged(Sender: TObject);
    procedure SizeChanged(Sender: TObject);
    procedure AccentChanged(Sender: TObject);
    procedure Relayout;
  public
    procedure ReportMetrics;
  protected
    procedure BuildScene; override;
    procedure ExtraKey(Key: Word; Shift: TShiftState; var Handled: Boolean); override;
  end;

procedure TDemo.ReportMetrics;
var
  I, S: Integer;
  V, Ink: TDEVec;
  C: TUIGlyphCache;
begin
  { printed once at startup: writing the widths down is how this demo is
    checked in a batch, without opening the window }
  C := UIGlyphCacheReady;
  for I := 0 to 3 do
    for S in [12, 15, 20, 28] do
      begin
        V := FSoftEng.GetTextSize(Samples[I], S * FScale);
        Ink := FSoftEng.GetTextInkSize(Samples[I], S * FScale);
        WriteLn(Format('metric size=%2d cell=%7.2fx%6.2f ink=%7.2fx%6.2f  "%s"',
          [S, V[0], V[1], Ink[0], Ink[1], Samples[I]]));
      end;
  WriteLn(Format('glyph cache: enabled=%s count=%d builds=%d',
    [BoolToStr(C.Enabled, True), C.Count, C.Builds]));
end;

{ Bytes are not characters.  TUIEdit keeps the caret as a byte offset because
  that is what it needs for slicing utf8; a readout for a human has to count
  code points instead, or typing one Chinese glyph would report three chars. }
function CharsBefore(const S: string; BytePos: Integer): Integer;
begin
  if BytePos <= 1 then
      Exit(0);
  if BytePos > Length(S) + 1 then
      BytePos := Length(S) + 1;
  Result := UIUtf8Count(Copy(S, 1, BytePos - 1));
end;

procedure TDemo.EditChanged(Sender: TObject);
begin
  FLive.Text := Format('typed %d chars, caret %d: %s',
    [UIUtf8Count(FEdit.Text), CharsBefore(FEdit.Text, FEdit.CaretPos) + 1,
     FEdit.Text]);
  Say(Format('edit: %d chars, caret at %d',
    [UIUtf8Count(FEdit.Text), CharsBefore(FEdit.Text, FEdit.CaretPos) + 1]));
  FView.InvalidateGL;
end;

procedure TDemo.Relayout;
var
  I, Y, S: Integer;
  V, Ink: TDEVec;
begin
  S := fSizeNow;
  Y := 156;
  for I := 0 to 3 do
    begin
      FLabels[I].Size := S;
      FLabels[I].Bounds := R(24, Y, 470, Round(S * 1.6));
      { the number in the second column is measured here, not written by hand }
      V := FSoftEng.GetTextSize(Samples[I], S * FScale);
      Ink := FSoftEng.GetTextInkSize(Samples[I], S * FScale);
      FMetrics[I].Text := Format('cell %0.0f x %0.0f   ink %0.0f x %0.0f',
        [V[0], V[1], Ink[0], Ink[1]]);
      FMetrics[I].Bounds := R(500, Y + Round(S * 0.4), 220, 18);
      Inc(Y, Round(S * 1.6) + 8);
    end;
  Say(Format('specimen %d px, device %0.1f px, scale %0.2f', [S, S * FScale, FScale]));
  FView.InvalidateGL;
end;

procedure TDemo.SizeChanged(Sender: TObject);
begin
  fSizeNow := Round(FSize.Value);
  Relayout;
end;

procedure TDemo.AccentChanged(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to 3 do
    if FAccent.Checked then
        FLabels[I].Color := FScene.Theme.Accent
    else
        FLabels[I].Color := FScene.Theme.Ink;
  Say(Format('specimen colour: %s', [BoolToStr(FAccent.Checked, 'accent', 'ink')]));
  FView.InvalidateGL;
end;

procedure TDemo.BuildScene;
var
  I, Y: Integer;
  Lb: TUILabel;
begin
  { 450 px left the two footer notes one pixel off the frame edge; 462 gives
    them a bottom margin }
  FWin := NewWindow('TEXT STUDIO  /  metrics, sizes, cache', 20, 12, 720, 462);

  Lb := TUILabel.Create;
  Lb.Bounds := R(24, 8, 660, 18);
  Lb.Text := 'One label class, four sizes; the right column is measured at run time.';
  FWin.Content.Add(Lb);

  FEdit := TUIEdit.Create;
  FEdit.Bounds := R(24, 30, 470, 34);
  FEdit.Text := 'type here, select, copy and paste';
  FEdit.Placeholder := 'edit me';
  FEdit.OnChange := EditChanged;
  FWin.Content.Add(FEdit);

  FAccent := TUIToggle.Create;
  FAccent.Caption := 'accent ink';
  FAccent.Bounds := R(506, 30, 138, 34);
  FAccent.OnChange := AccentChanged;
  FWin.Content.Add(FAccent);

  FLive := TUILabel.Create;
  FLive.Bounds := R(24, 68, 660, 18);
  FLive.Text := 'edit echo appears here';
  FLive.Size := 12;
  FLive.Color := FScene.Theme.Muted;
  FWin.Content.Add(FLive);

  Lb := TUILabel.Create;
  Lb.Bounds := R(24, 92, 660, 18);
  Lb.Text := 'specimen size';
  FWin.Content.Add(Lb);

  FSize := TUISlider.Create;
  FSize.Bounds := R(24, 112, 660, 26);
  FSize.Min := 12;
  FSize.Max := 40;
  FSize.Value := 15;
  FSize.Step := 1;
  FSize.OnChange := SizeChanged;
  FWin.Content.Add(FSize);
  fSizeNow := 15;

  Y := 156;
  for I := 0 to 3 do
    begin
      FLabels[I] := TUILabel.Create;
      FLabels[I].Text := Samples[I];
      FLabels[I].Size := 15;
      FLabels[I].Bounds := R(24, Y, 470, 24);
      FWin.Content.Add(FLabels[I]);

      { the measured cell, refreshed by Relayout on every slider move }
      FMetrics[I] := TUILabel.Create;
      FMetrics[I].Text := '';
      FMetrics[I].Size := 12;
      FMetrics[I].Color := FScene.Theme.Muted;
      FMetrics[I].Bounds := R(500, Y + 6, 220, 18);
      FWin.Content.Add(FMetrics[I]);
      Inc(Y, 30);
    end;

  Lb := TUILabel.Create;
  Lb.Bounds := R(24, 318, 660, 18);
  Lb.Text := 'Cell vs ink: the engine reserves the line box, the ink is what actually marks the surface.';
  Lb.Size := 12;
  Lb.Color := FScene.Theme.Muted;
  FWin.Content.Add(Lb);

  Lb := TUILabel.Create;
  Lb.Bounds := R(24, 342, 660, 18);
  { Colour markup goes through the engine parser, so a label can carry runs the
    single-colour host renderer could never paint. }
  Lb.Text := 'Colour runs: |color(0.35,1,0.55)|green|| |color(1,0.62,0.35)|amber|| |color(0.45,0.75,1)|blue||.';
  Lb.Size := 12;
  Lb.Color := FScene.Theme.Muted;
  FWin.Content.Add(Lb);

  Relayout;
  Say('drag the slider, type in the box, F3 toggles the glyph cache');
end;

procedure TDemo.ExtraKey(Key: Word; Shift: TShiftState; var Handled: Boolean);
var
  C: TUIGlyphCache;
begin
  Handled := False;
  if Key = 114 then { F3, after the host has flipped the switch }
    begin
      C := UIGlyphCacheReady;
      Say(Format('glyph cache %s - %d sheets, %d builds, %d hits, %d misses',
        [BoolToStr(C.Enabled, 'on', 'off'), C.Count, C.Builds, C.Hits, C.Misses]));
    end;
end;

var
  Demo: TDemo;
begin
  Application.Initialize;
  Application.Title := '328_textstudio';
  Demo := TDemo.CreateNew(Application);
  Demo.Caption := 'Z UI 328  -  typography';
  Demo.ReportMetrics;
  Demo.Show;
  Application.Run;
end.

