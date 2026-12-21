unit Z.DrawEngine.UI.Image;

{
  Picture control.

  The UI layer had no way to show a bitmap, which is the one thing every game
  window needs: an inventory icon, a portrait, a map thumbnail, a shop card.

  Two pieces:
    * TUIImage - a view that draws one raster.  The raster is a plain TMRaster,
      so the same control works with a PNG loaded from disk, a frame captured
      from a camera, or a raster the host built itself.
    * TUIImageCache - path to raster, shared.  A list of 500 rows with 40
      distinct icons should decode 40 files, not 500.

  Fit modes follow the usual four: Stretch fills the box and ignores the aspect,
  Fit keeps the aspect inside the box, Fill keeps the aspect and covers the box
  (cropping the overflow to the box), Tile repeats at native size.
}

{ Delphi rejects the MODE directive; FPC needs it for Delphi semantics. }
{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}{$H+}

interface

uses
  Z.PascalStrings, SysUtils, Classes, Math,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core;

type
  TUIImageFit = (ifStretch, ifFit, ifFill, ifTile);

  TUIImageCache = class;

  TUIImage = class(TUIView)
  private
    FRaster: TMRaster;
    FOwns: Boolean;
    FFile: SystemString;
    FFit: TUIImageFit;
    FAlpha: TDEFloat;
    FShowFrame: Boolean;
    FPlaceholder: SystemString;
    FCache: TUIImageCache;
    FOnClick: TNotifyEvent;
    FClickable: Boolean;
    procedure SetFile(const V: SystemString);
    procedure SetFit(const V: TUIImageFit);
    procedure SetClickable(const V: Boolean);
    procedure SetCache(const V: TUIImageCache);
    procedure Release;
    function SourceSize(out W, H: TDEFloat): Boolean;
  protected
    procedure DoPaint(D: TDrawEngine); override;
    procedure DoAutoSize; override;
    procedure DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean); override;
  public
    constructor Create; override;
    destructor Destroy; override;
    { Adopts ARaster (takes ownership) and drops any loaded file. }
    procedure Adopt(ARaster: TMRaster);
    { The picture box the raster is drawn into, in screen pixels.  A host that
      wants to place a caption under the picture uses this. }
    function PictureRect: TUIRect;

    property PictureFile: SystemString read FFile write SetFile;
    property Picture: TMRaster read FRaster;
    property Fit: TUIImageFit read FFit write SetFit;
    property Alpha: TDEFloat read FAlpha write FAlpha;
    property ShowFrame: Boolean read FShowFrame write FShowFrame;
    { Drawn centred when there is no picture, so an empty slot still reads as a
      slot instead of a hole. }
    property Placeholder: SystemString read FPlaceholder write FPlaceholder;
    { A picture that behaves like a button: hand cursor, hit test on, and a
      focus ring while the pointer is over it.  The gallery thumbnails use it. }
    property Clickable: Boolean read FClickable write SetClickable;
    { Share decoded bitmaps with other views.  nil (default) means this view
      owns its own raster and decodes the file itself. }
    property Cache: TUIImageCache read FCache write SetCache;
    property OnClick: TNotifyEvent read FOnClick write FOnClick;
  end;

  { Path -> raster.  Case-insensitive, keeps the decoded bitmap so a gallery or
    a list reuses it.  Not thread safe; the UI thread owns it.

    Plain arrays rather than a TStringList: a cache holds tens of entries, a
    linear scan costs nothing, and it keeps the entry list from having its own
    lifetime rules to get wrong. }
  TUIImageCache = class
  private
    FPaths: array of SystemString;
    FRasters: array of TMRaster;
    FMisses: array of SystemString;
    function FindPath(const FileName: SystemString): Integer;
    function IsMiss(const FileName: SystemString): Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    { nil when the file cannot be decoded; the miss is remembered so a broken
      path costs one attempt, not one per frame. }
    function Get(const FileName: SystemString): TMRaster;
    procedure Clear;
    function GetCount: Integer;
    property Count: Integer read GetCount;
  end;

implementation

{ --------------------------------- TUIImage ------------------------------- }

constructor TUIImage.Create;
begin
  inherited Create;
  FRaster := nil;
  FOwns := False;
  FFit := ifFit;
  FAlpha := 1;
  FShowFrame := False;
  FPlaceholder := '';
  HitTestable := False;
end;

destructor TUIImage.Destroy;
begin
  Release;
  inherited Destroy;
end;

procedure TUIImage.Release;
begin
  if FOwns and (FRaster <> nil) then
    begin
      { The GL backend keeps a tile per external raster and offers no free
        notification; IsChanged forces a re-upload if the address is reused. }
      FRaster.IsChanged := True;
      FreeAndNil(FRaster);
    end;
  FRaster := nil;
  FOwns := False;
end;

procedure TUIImage.Adopt(ARaster: TMRaster);
begin
  Release;
  FRaster := ARaster;
  FOwns := True;
  FFile := '';
  if AutoSize then
      AutoSizeSelf;
  Repaint;
end;

procedure TUIImage.SetFile(const V: SystemString);
var
  R: TMRaster;
begin
  if FFile = V then
      Exit;
  FFile := V;
  Release;
  if (V <> '') and (FCache <> nil) then
    begin
      FRaster := FCache.Get(V);
      FOwns := False;
    end
  else if V <> '' then
    begin
      R := TMRaster.Create;
      try
        R.LoadFromFile(V);
      except
        FreeAndNil(R);
      end;
      if R <> nil then
        begin
          FRaster := R;
          FOwns := True;
        end;
    end;
  if AutoSize then
      AutoSizeSelf;
  Repaint;
end;

procedure TUIImage.SetCache(const V: TUIImageCache);
var
  S: SystemString;
begin
  if FCache = V then
      Exit;
  FCache := V;
  if FFile <> '' then
    begin
      { Reload through the new owner so the old raster is not leaked. }
      S := FFile;
      Release;
      FFile := '';
      SetFile(S);
    end;
end;

procedure TUIImage.SetClickable(const V: Boolean);
begin
  FClickable := V;
  HitTestable := V;
  if V then
      Cursor := ucHand;
  Repaint;
end;

procedure TUIImage.SetFit(const V: TUIImageFit);
begin
  if FFit = V then
      Exit;
  FFit := V;
  Repaint;
end;

procedure TUIImage.DoAutoSize;
var
  W, H: TDEFloat;
begin
  if SourceSize(W, H) then
      Bounds := UIRectWH(Left, Top, W, H);
end;

function TUIImage.SourceSize(out W, H: TDEFloat): Boolean;
begin
  Result := FRaster <> nil;
  if Result then
    begin
      W := FRaster.Width;
      H := FRaster.Height;
    end
  else
    begin
      W := 0;
      H := 0;
    end;
end;

function TUIImage.PictureRect: TUIRect;
var
  R: TUIRect;
  SW, SH, BW, BH, S: TDEFloat;
begin
  R := ScreenRect;
  if (FRaster = nil) or (FFit = ifStretch) then
      Exit(R);
  SW := FRaster.Width;
  SH := FRaster.Height;
  if (SW <= 0) or (SH <= 0) then
      Exit(R);
  BW := UIRectWidth(R);
  BH := UIRectHeight(R);
  case FFit of
    ifFit, ifFill:
      begin
        S := Min(BW / SW, BH / SH);
        if FFit = ifFill then
            S := Max(BW / SW, BH / SH);
        Result := UIRectWH(R[0, 0] + (BW - SW * S) * 0.5,
          R[0, 1] + (BH - SH * S) * 0.5, SW * S, SH * S);
      end;
  else
    Result := R;
  end;
end;

procedure TUIImage.DoMouseDown(const P: TUIPointerEvent; var Handled: Boolean);
begin
  if not Enabled then
      Exit;
  if Assigned(FOnClick) then
    begin
      FOnClick(Self);
      Handled := True;
    end;
end;

procedure TUIImage.DoPaint(D: TDrawEngine);
var
  Th: TUITheme;
  R, DR: TUIRect;
  SW, SH: TDEFloat;
  X, Y: TDEFloat;
begin
  Th := Theme;
  R := ScreenRect;
  if FShowFrame then
    begin
      D.FillBox(R, Th.FieldBg);
      UIFrame(D, R, Th.FieldStroke, Round(Th.Stroke));
      R := UIInflate(R, -1);
    end;

  if FRaster = nil then
    begin
      if FPlaceholder <> '' then
          UIDrawTextCentered(D, R, FPlaceholder, Th.FontSmall, Th.Muted);
      Exit;
    end;

  SW := FRaster.Width;
  SH := FRaster.Height;
  if (SW <= 0) or (SH <= 0) then
      Exit;

  if FFit = ifTile then
    begin
      { Repeat at native size.  Whole tiles only: a half tile at the edge reads
        as a seam, and the box is clipped by the window anyway. }
      Y := R[0, 1];
      while Y < R[1, 1] do
        begin
          X := R[0, 0];
          while X < R[1, 0] do
            begin
              D.DrawPicture(FRaster, RectV2(0, 0, SW, SH),
                RectV2(X, Y, Min(X + SW, R[1, 0]), Min(Y + SH, R[1, 1])),
                FAlpha);
              X := X + SW;
            end;
          Y := Y + SH;
        end;
      Exit;
    end;

  DR := PictureRect;
  D.DrawPicture(FRaster, RectV2(0, 0, SW, SH),
    RectV2(DR[0, 0], DR[0, 1], DR[1, 0], DR[1, 1]), FAlpha);
  { A clickable picture says so under the pointer. }
  if FClickable and IsHover then
      UIFrame(D, UIInflate(R, -1.5), Th.FocusRing, 2);
end;

{ ------------------------------- TUIImageCache ---------------------------- }

constructor TUIImageCache.Create;
begin
  SetLength(FPaths, 0);
  SetLength(FRasters, 0);
  SetLength(FMisses, 0);
end;

destructor TUIImageCache.Destroy;
begin
  Clear;
  inherited Destroy;
end;

function TUIImageCache.FindPath(const FileName: SystemString): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to High(FPaths) do
      if SameText(FPaths[I], FileName) then
          Exit(I);
end;

function TUIImageCache.IsMiss(const FileName: SystemString): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to High(FMisses) do
      if SameText(FMisses[I], FileName) then
          Exit(True);
end;

procedure TUIImageCache.Clear;
var
  I: Integer;
  R: TMRaster;
begin
  for I := 0 to High(FRasters) do
    begin
      R := FRasters[I];
      if R <> nil then
        begin
          R.IsChanged := True;
          FreeAndNil(R);
          FRasters[I] := nil;
        end;
    end;
  SetLength(FRasters, 0);
  SetLength(FPaths, 0);
  SetLength(FMisses, 0);
end;

function TUIImageCache.GetCount: Integer;
begin
  Result := Length(FPaths);
end;

function TUIImageCache.Get(const FileName: SystemString): TMRaster;
var
  I: Integer;
  R: TMRaster;
begin
  Result := nil;
  if FileName = '' then
      Exit;
  I := FindPath(FileName);
  if I >= 0 then
      Exit(FRasters[I]);
  if IsMiss(FileName) then
      Exit;

  R := TMRaster.Create;
  try
    R.LoadFromFile(FileName);
  except
    FreeAndNil(R);
  end;
  { A file that decodes to nothing is a miss, not a cache entry: keeping it
    would make every later lookup answer "yes, an empty picture". }
  if (R = nil) or (R.Width <= 0) or (R.Height <= 0) then
    begin
      if R <> nil then
          FreeAndNil(R);
      I := Length(FMisses);
      SetLength(FMisses, I + 1);
      FMisses[I] := FileName;
      Exit;
    end;

  I := Length(FPaths);
  SetLength(FPaths, I + 1);
  SetLength(FRasters, I + 1);
  FPaths[I] := FileName;
  FRasters[I] := R;
  Result := R;
end;

end.
