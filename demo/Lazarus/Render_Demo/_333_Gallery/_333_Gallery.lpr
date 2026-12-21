program _333_Gallery;

{
  Z UI demo 333 - the picture control on its own.

  What this page teaches
  ----------------------
    * TUIImage in four fit modes.  Fit keeps the aspect inside the box, Fill
      keeps the aspect and crops, Stretch fills and distorts, Tile repeats at
      native size.  Switch them and watch the same file behave four ways;
    * clickable pictures: a thumbnail is a TUIImage with Clickable set, so it
      gets the hand cursor, a hover ring and an OnClick - no button wrapper and
      no host painting;
    * one decode per file: six thumbnails and the main view share a
      TUIImageCache, so the gallery decodes six files, not twelve;
    * composition with the engine: the pictures are ordinary rasters, so a
      capture, a camera frame or a generated bitmap drops in the same way.

  What to click
  -------------
    a thumbnail      shows that page in the main view
    PREV / NEXT      cycles
    the fit combo    Stretch / Fit / Fill / Tile
    the alpha slider the picture fades over the panel background
}

{$MODE DELPHI}{$H+}
{$APPTYPE GUI}

uses
  Interfaces, Forms, Controls, Graphics, Classes, SysUtils, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core,
  Z.DrawEngine.UI.Widgets, Z.DrawEngine.UI.Window, Z.DrawEngine.UI.List,
  Z.DrawEngine.UI.Combo, Z.DrawEngine.UI.Image, Z.DrawEngine.UI.Text,
  ZUIDemo.Host;

const
  SHOTS = 6;
  NAMES: array[0..SHOTS - 1] of string = (
    '326 control set', '327 window stack', '328 text studio',
    '329 form flow', '330 menu lab', '331 clip lab');

type
  TDemo = class(TZUIDemoForm)
  private
    FWin: TUIWindow;
    FMain: TUIImage;
    FThumbs: array[0..SHOTS - 1] of TUIImage;
    FCache: TUIImageCache;
    FCombo: TUICombo;
    FSlider: TUISlider;
    FCap: TUILabel;

    FIndex: Integer;
    procedure ThumbClick(Sender: TObject);
    procedure FitChange(Sender: TObject);
    procedure AlphaChange(Sender: TObject);
    procedure PrevClick(Sender: TObject);
    procedure NextClick(Sender: TObject);
    procedure ShowShot(const Index: Integer);
    function ShotFile(const Index: Integer): string;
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

function TDemo.Media: string;
begin
  Result := ExtractFilePath(ExpandFileName(ParamStr(0))) + '..\_333_Gallery\media\';
end;

destructor TDemo.Destroy;
begin
  FreeAndNil(FCache);
  inherited Destroy;
end;

function TDemo.ShotFile(const Index: Integer): string;
begin
  Result := Media + 'g' + IntToStr(Index + 1) + '.png';
end;

procedure TDemo.ShowShot(const Index: Integer);
begin
  FIndex := Index;
  if FIndex < 0 then
      FIndex := SHOTS - 1;
  if FIndex >= SHOTS then
      FIndex := 0;
  FMain.PictureFile := ShotFile(FIndex);
  FCap.Text := Format('%d / %d   %s', [FIndex + 1, SHOTS, NAMES[FIndex]]);
  Say('showing ' + NAMES[FIndex] + '   -   click a thumbnail or use PREV / NEXT');
end;

procedure TDemo.ThumbClick(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to SHOTS - 1 do
      if Sender = FThumbs[I] then
        begin
          ShowShot(I);
          Exit;
        end;
end;

procedure TDemo.FitChange(Sender: TObject);
begin
  case FCombo.ItemIndex of
    0: FMain.Fit := ifStretch;
    1: FMain.Fit := ifFit;
    2: FMain.Fit := ifFill;
  else
    FMain.Fit := ifTile;
  end;
  Say('fit mode: ' + FCombo.Items[FCombo.ItemIndex]);
end;

procedure TDemo.AlphaChange(Sender: TObject);
begin
  FMain.Alpha := FSlider.Value / 100;
  Say(Format('picture alpha %.0f%%', [FSlider.Value]));
end;

procedure TDemo.PrevClick(Sender: TObject);
begin
  ShowShot(FIndex - 1);
end;

procedure TDemo.NextClick(Sender: TObject);
begin
  ShowShot(FIndex + 1);
end;

procedure TDemo.BuildScene;
var
  Lb: TUILabel;
  B: TUIButton;
  I: Integer;
begin
  FCache := TUIImageCache.Create;
  FWin := NewWindow('GALLERY  /  TUIImage, four fit modes, clickable thumbs', 16, 8, 720, 470);
  FWin.Anchors := [akLeft, akTop, akRight, akBottom];

  Lb := TUILabel.Create;
  Lb.Bounds := R(16, 6, 680, 20);
  Lb.Text := 'Click a thumbnail (a clickable TUIImage), change the fit mode, drag the alpha.';
  FWin.Content.Add(Lb);

  FMain := TUIImage.Create;
  FMain.Bounds := R(16, 32, 468, 300);
  FMain.Anchors := [akLeft, akTop, akRight, akBottom];
  FMain.Cache := FCache;
  FMain.Fit := ifFit;
  FMain.ShowFrame := True;
  FMain.Placeholder := 'no picture';
  FWin.Content.Add(FMain);

  FCap := TUILabel.Create;
  FCap.Bounds := R(16, 336, 300, 22);
  FCap.Anchors := [akLeft, akTop, akRight];
  FCap.Text := '1 / 6';
  FWin.Content.Add(FCap);
  for I := 0 to SHOTS - 1 do
    begin
      FThumbs[I] := TUIImage.Create;
      FThumbs[I].Bounds := R(16 + I * 79, 362, 72, 54);
      FThumbs[I].Anchors := [akLeft, akTop];
      FThumbs[I].Cache := FCache;
      FThumbs[I].Fit := ifFill;
      FThumbs[I].ShowFrame := True;
      FThumbs[I].Clickable := True;
      FThumbs[I].OnClick := ThumbClick;
      FThumbs[I].PictureFile := ShotFile(I);
      FWin.Content.Add(FThumbs[I]);
    end;

  Lb := TUILabel.Create;
  Lb.Bounds := R(500, 40, 200, 20);
  Lb.Anchors := [akLeft, akRight];
  Lb.Text := 'fit mode';
  FWin.Content.Add(Lb);

  FCombo := TUICombo.Create;
  FCombo.Bounds := R(500, 62, 196, 34);
  FCombo.Anchors := [akLeft, akRight];
  FCombo.OnChange := FitChange;
  FWin.Content.Add(FCombo);
  FCombo.Items.Add('Stretch');
  FCombo.Items.Add('Fit');
  FCombo.Items.Add('Fill');
  FCombo.Items.Add('Tile');
  FCombo.ItemsChanged;
  FCombo.ItemIndex := 1;

  Lb := TUILabel.Create;
  Lb.Bounds := R(500, 112, 200, 20);
  Lb.Anchors := [akLeft, akRight];
  Lb.Text := 'alpha';
  FWin.Content.Add(Lb);

  FSlider := TUISlider.Create;
  FSlider.Bounds := R(500, 134, 196, 36);
  FSlider.Anchors := [akLeft, akRight];
  FSlider.Min := 10;
  FSlider.Max := 100;
  FSlider.Value := 100;
  FSlider.OnChange := AlphaChange;
  FWin.Content.Add(FSlider);

  B := TUIButton.Create;
  B.Caption := 'PREV';
  B.Bounds := R(500, 190, 92, 34);
  B.Anchors := [akLeft, akRight];
  B.OnClick := PrevClick;
  FWin.Content.Add(B);

  B := TUIButton.Create;
  B.Caption := 'NEXT';
  B.Bounds := R(604, 190, 92, 34);
  B.Anchors := [akLeft, akRight];
  B.OnClick := NextClick;
  FWin.Content.Add(B);

  Lb := TUILabel.Create;
  Lb.Bounds := R(500, 240, 196, 80);
  Lb.Anchors := [akLeft, akTop, akRight];
  { Three short lines instead of one long one: a 196 px column would ellipsise
    the sentence, and an ellipsis in the panel reads as missing text. }
  Lb.Text := 'Pages 326-331,' + #10 + 'captured live from' + #10 + 'the running demos.';
  FWin.Content.Add(Lb);

  FIndex := 0;
  FMain.PictureFile := ShotFile(0);
  FCap.Text := '1 / 6   ' + NAMES[0];
  Say('click a thumbnail, switch the fit mode, drag alpha');
end;

var
  Demo: TDemo;
begin
  Application.Initialize;
  Application.Title := '333_gallery';
  Demo := TDemo.CreateNew(Application);
  Demo.Caption := 'Z UI 333  -  picture and gallery';
  Demo.Show;
  Application.Run;
end.
