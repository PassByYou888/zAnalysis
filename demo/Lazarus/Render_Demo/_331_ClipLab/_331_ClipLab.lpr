program _331_ClipLab;

{
  Z UI demo 275 - the host clip stack.

  Two identical panes of artwork are painted under the tree.  The right pane is
  drawn inside PushClip, the left one is not, so the difference is the clip and
  nothing else.  Four sliders move the clip rectangle while the artwork stays
  put, and the status line prints what the rectangle is.

  What to click
  -------------
    the four sliders     move the clip rectangle of the right pane
    MATCH LEFT           copies the right pane's rectangle from the left pane's
                         frame so both look the same: the clip covers all of it
    SHRINK               pulls all four edges in by a step
    EXPAND               pushes them back out
    F1 / F2              the clip is on the command list, so the software
                         rasterizer and GL both cut at the same place

  What to look for
  ----------------
    filled boxes, pictures and lines stop exactly on the rectangle: those are
    exact clips.  Text is drawn as one cached sheet and can only be cut at whole
    rows: that is the documented limit of the software backend, and this demo
    puts a word across the right edge so it can be seen.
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

type
  TDemo = class(TZUIDemoForm)
  private
    FWin: TUIWindow;
    SX0, SY0, SX1, SY1: TUISlider;
    FInfo: TUILabel;
    FX0, FY0, FX1, FY1: Integer;
    procedure Changed(Sender: TObject);
    procedure MatchLeft(Sender: TObject);
    procedure Shrink(Sender: TObject);
    procedure Expand(Sender: TObject);
    procedure Sync;
  public
    procedure ApplyArgv;
    procedure PaintPane(D: TDrawEngine; X, Y, W, H: Integer; ClipIt: Boolean);
  protected
    procedure BuildScene; override;
    procedure PaintBackdrop(D: TDrawEngine); override;
  end;

const
  { the artwork, in device pixels, the same in both panes }
  PaneW = 300;
  PaneH = 210;
  PaneY = 60;

procedure TDemo.Sync;
begin
  FX0 := Round(SX0.Value);
  FY0 := Round(SY0.Value);
  FX1 := Round(SX1.Value);
  FY1 := Round(SY1.Value);
  if FX1 <= FX0 + 8 then
      FX1 := FX0 + 8;
  if FY1 <= FY0 + 8 then
      FY1 := FY0 + 8;
  FInfo.Text := Format('clip %d,%d - %d,%d' + sLineBreak + '%d x %d px',
    [FX0, FY0, FX1, FY1, FX1 - FX0, FY1 - FY0]);
  Say(Format('clip %d,%d - %d,%d: shapes cut exactly, text at whole rows', [FX0, FY0, FX1, FY1]));
  FView.InvalidateGL;
end;

procedure TDemo.Changed(Sender: TObject);
begin
  Sync;
end;

procedure TDemo.MatchLeft(Sender: TObject);
begin
  SX0.Value := 0;
  SY0.Value := 0;
  SX1.Value := PaneW;
  SY1.Value := PaneH;
  Sync;
  Say('clip matches the whole pane - the two halves must now be identical');
end;

procedure TDemo.Shrink(Sender: TObject);
begin
  SX0.Value := Min(SX0.Value + 12, PaneW - 40);
  SY0.Value := Min(SY0.Value + 12, PaneH - 40);
  SX1.Value := Max(SX1.Value - 12, SX0.Value + 12);
  SY1.Value := Max(SY1.Value - 12, SY0.Value + 12);
  Sync;
end;

procedure TDemo.Expand(Sender: TObject);
begin
  SX0.Value := Max(SX0.Value - 12, 0);
  SY0.Value := Max(SY0.Value - 12, 0);
  SX1.Value := Min(SX1.Value + 12, PaneW);
  SY1.Value := Min(SY1.Value + 12, PaneH);
  Sync;
end;

procedure TDemo.PaintPane(D: TDrawEngine; X, Y, W, H: Integer; ClipIt: Boolean);
var
  I: Integer;
  T: TUITheme;
begin
  T := FScene.Theme;
  D.FillBox(UIRectWH(X, Y, W, H), 0, DEColor(0.10, 0.12, 0.16, 1));
  if ClipIt then
      D.PushClip(X + FX0, Y + FY0, X + FX1, Y + FY1);

  { stripes: a fill, so the edge lands exactly on the rectangle }
  for I := 0 to 12 do
      D.FillBox(UIRectWH(X + I * 26, Y, 13, H), 0,
        DEColor(0.14 + (I mod 3) * 0.04, 0.18, 0.26, 1));

  { lines: exact too }
  for I := 0 to 8 do
      D.DrawLine(DEVec(X, Y + I * 26), DEVec(X + W, Y + 18 + I * 24),
        DEColor(0.22, 0.70, 0.86, 1), 1);

  { a block of accent ink in the middle: it is meant to be cut }
  D.FillBox(UIRectWH(X + 96, Y + 74, 140, 62), 0, DEColor(0.20, 0.80, 0.95, 0.55));

  { a word placed so the right edge of the clip crosses it }
  D.DrawText('CLIPPED', 26, UIRectWH(X + 150, Y + 88, 200, 34), T.Ink, False);

  if ClipIt then
      D.PopClip;

  { the rectangle itself is drawn outside the clip, so it is always complete }
  D.DrawLine(DEVec(X + FX0, Y + FY0), DEVec(X + FX1, Y + FY0), DEColor(1, 0.62, 0.22, 1), 1);
  D.DrawLine(DEVec(X + FX1, Y + FY0), DEVec(X + FX1, Y + FY1), DEColor(1, 0.62, 0.22, 1), 1);
  D.DrawLine(DEVec(X + FX1, Y + FY1), DEVec(X + FX0, Y + FY1), DEColor(1, 0.62, 0.22, 1), 1);
  D.DrawLine(DEVec(X + FX0, Y + FY1), DEVec(X + FX0, Y + FY0), DEColor(1, 0.62, 0.22, 1), 1);
end;

procedure TDemo.PaintBackdrop(D: TDrawEngine);
var
  W, RX: Integer;
begin
  inherited PaintBackdrop(D);
  { The right pane follows the frame.  Pinned at 400 it lost half of itself as
    soon as the window was narrowed, and "the window can be resized" then only
    held for the left half of the page. }
  W := Round(FLogicalW * FScale);
  RX := W - PaneW - 40;
  if RX < 40 + PaneW + 24 then
      RX := 40 + PaneW + 24;
  { left: no clip at all }
  PaintPane(D, 40, PaneY, PaneW, PaneH, False);
  { right: the same painting, wrapped in the clip }
  PaintPane(D, RX, PaneY, PaneW, PaneH, True);
end;

procedure TDemo.BuildScene;
var
  Lb: TUILabel;
  B: TUIButton;
begin
  { the panes are painted under the tree, so the window sits below them }
  FWin := NewWindow('CLIPLAB  /  left: no clip   right: clipped', 20, 278, 700, 200);

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 6, 640, 18);
  Lb.Text := 'Left: no clip.  Right: the same art inside PushClip.';
  FWin.Content.Add(Lb);

  SX0 := TUISlider.Create;
  SX0.Bounds := R(120, 30, 150, 22);
  SX0.Min := 0; SX0.Max := PaneW; SX0.Value := 30; SX0.Step := 2;
  FWin.Content.Add(SX0);
  SX0.OnChange := Changed;

  SY0 := TUISlider.Create;
  SY0.Bounds := R(120, 56, 150, 22);
  SY0.Min := 0; SY0.Max := PaneH; SY0.Value := 24; SY0.Step := 2;
  FWin.Content.Add(SY0);
  SY0.OnChange := Changed;

  SX1 := TUISlider.Create;
  SX1.Bounds := R(120, 82, 150, 22);
  SX1.Min := 0; SX1.Max := PaneW; SX1.Value := 220; SX1.Step := 2;
  FWin.Content.Add(SX1);
  SX1.OnChange := Changed;

  SY1 := TUISlider.Create;
  SY1.Bounds := R(120, 108, 150, 22);
  SY1.Min := 0; SY1.Max := PaneH; SY1.Value := 170; SY1.Step := 2;
  FWin.Content.Add(SY1);
  SY1.OnChange := Changed;

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 30, 100, 18);
  Lb.Text := 'left edge';
  FWin.Content.Add(Lb);
  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 56, 100, 18);
  Lb.Text := 'top edge';
  FWin.Content.Add(Lb);
  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 82, 100, 18);
  Lb.Text := 'right edge';
  FWin.Content.Add(Lb);
  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 108, 100, 18);
  Lb.Text := 'bottom edge';
  FWin.Content.Add(Lb);

  B := TUIButton.Create;
  B.Caption := 'MATCH LEFT';
  B.Bounds := R(300, 30, 150, 32);
  B.OnClick := MatchLeft;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'SHRINK';
  B.Bounds := R(300, 70, 150, 32);
  B.OnClick := Shrink;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'EXPAND';
  B.Bounds := R(300, 110, 150, 32);
  B.OnClick := Expand;
  FWin.Content.Add(B);

  FInfo := TUILabel.Create;
  FInfo.Bounds := R(466, 26, 218, 80);
  { the readout sits in the right pane and follows the frame, so resizing the
    window does not lock it at its creation width }
  FInfo.Anchors := [akTop, akRight];
  { two lines on purpose: the caption block is centred as a block, which is what
    exercises the multi line path of the label }
  FInfo.Text := 'clip 30,24 - 220,170' + sLineBreak + '190 x 146 px';
  FInfo.Size := 12;
  FWin.Content.Add(FInfo);

  Say('drag the four sliders: filled shapes and lines stop exactly, text stops at a row');
  { --cliprect x0,y0,x1,y1 [--noclip] drives the rectangle from the command line,
    so a batch run can compare two frames without touching the mouse }
  ApplyArgv;
  Sync;
end;

{ A batch needs a fixed rectangle: --cliprect 60,60,140,120 }
procedure TDemo.ApplyArgv;
var
  i, a, b, c, d: Integer;
  S: string;
begin
  for i := 1 to ParamCount do
    begin
      if ParamStr(i) = '--cliprect' then
        begin
          S := ParamStr(i + 1);
          a := StrToIntDef(Copy(S, 1, Pos(',', S) - 1), FX0);
          S := Copy(S, Pos(',', S) + 1, MaxInt);
          b := StrToIntDef(Copy(S, 1, Pos(',', S) - 1), FY0);
          S := Copy(S, Pos(',', S) + 1, MaxInt);
          c := StrToIntDef(Copy(S, 1, Pos(',', S) - 1), FX1);
          S := Copy(S, Pos(',', S) + 1, MaxInt);
          d := StrToIntDef(S, FY1);
          SX0.Value := a;
          SY0.Value := b;
          SX1.Value := c;
          SY1.Value := d;
        end;
    end;
end;

var
  Demo: TDemo;
begin
  Application.Initialize;
  Application.Title := '331_cliplab';
  Demo := TDemo.CreateNew(Application);
  Demo.Caption := 'Z UI 331  -  clip stack';
  Demo.Show;
  Application.Run;
end.
