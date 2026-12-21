unit LearnDemo.Canvas;

{
  Lazarus/FPC port of the Learn_Demo drawing surface.

  The Delphi suite painted its charts with a TDrawEngine software rasterizer and
  handed the finished TMRaster to an FMX TImage.  FPC has no FMX, so this unit
  keeps the same idea (offscreen raster, one owner, one flush) and the Lazarus
  host presents the raster through the Z.DrawEngine OpenGL control instead.

  Why an offscreen raster instead of drawing straight into the GL engine:
    * the layouts were tuned against the raster backend's integer text metrics;
      the GL backend rounds glyph boxes differently, so a direct GL port would
      shift every label and force a second layout pass on 39 demos;
    * the acceptance image (<exe>_preview.png) is then byte-for-byte the same
      surface the user sees, with no read-back rounding;
    * it keeps one code path for preview, self test and the window.

  Design space: DesignWidth/DesignHeight map layout coordinates onto the raster
  with one uniform scale plus centering, so a demo can be re-rendered at another
  size without touching a single coordinate.

  Queued-command ordering: TDrawEngine queues vector commands and flushes them
  later.  A direct pixel write or a raster blit must not be overpainted by an
  older queued command, so both commit the queue first (see MarkQueued/Commit).
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Math, Classes,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine;

type
  TLearnCanvas = class
  private
    FEngine: TDrawEngine;
    FRaster: TMRaster;
    FWidth, FHeight: Integer;
    FBackground: TRColor;
    FQueuedSinceFlush: Boolean;
    FDesignW, FDesignH: Integer;
    FScale: Double;
    FTextScale: Double;
    FOffX, FOffY: Double;
    function GetPixel(const X, Y: Integer): TRasterColor;
    procedure SetPixel(const X, Y: Integer; const Value: TRasterColor);
    function GetWidth: Integer;
    function GetHeight: Integer;
    procedure RecomputeViewport;
    function SX(const X: Double): Double;
    function SY(const Y: Double): Double;
    procedure Commit;
  public
    constructor Create;
    destructor Destroy; override;
    procedure SetSize(const W, H: Integer); overload;
    procedure SetSize(const W, H: Integer; const Bg: TRColor); overload;
    procedure FillRect(const X1, Y1, X2, Y2: Double; const C: TRColor);
    procedure LineF(const X1, Y1, X2, Y2: Double; const C: TRColor;
      const AntiAlias: Boolean = False);
    procedure DrawText(const Text: string; const X, Y: Double;
      const Size: Integer; const C: TRColor);
    { Same as DrawText but never crosses RightEdge: the size steps down first,
      then the tail is cut with an ellipsis. }
    procedure DrawTextFit(const Text: string; const X, Y: Double;
      const Size: Integer; const RightEdge: Double; const C: TRColor);
    procedure DrawRaster(const Source: TMRaster; const SrcRect, DestRect: TRectV2;
      const Bilinear: Boolean = True; const Alpha: Single = 1.0);
    function TextSize(const Text: string; const Size: Integer): TVec2;
    procedure FillCircle(const Center: TVec2; const Radius: Double;
      const C: TRColor);
    procedure DrawCircle(const Center: TVec2; const Radius: Double;
      const C: TRColor);
    procedure Flush;
    procedure SaveToFile(const FileName: string);
    property Engine: TDrawEngine read FEngine;
    property Raster: TMRaster read FRaster;
    property Width: Integer read GetWidth;
    property Height: Integer read GetHeight;
    { Layout space. 0 means "same as the raster", i.e. no scaling. }
    property DesignWidth: Integer read FDesignW write FDesignW;
    property DesignHeight: Integer read FDesignH write FDesignH;
    property ScaleFactor: Double read FScale;
    { Extra multiplier for glyph sizes only; geometry keeps its design units. }
    property TextScale: Double read FTextScale write FTextScale;
    property Pixel[const X, Y: Integer]: TRasterColor read GetPixel write SetPixel;
  end;

function NewLearnCanvas: TLearnCanvas;

implementation

{ Returns True when TDrawEngine would read this text as inline style markup:
  at least one complete |...| pair, i.e. an even count of two or more pipes. }
function LooksLikeStyleMarkup(const S: string): Boolean;
var
  I, Count: Integer;
begin
  Count := 0;
  for I := 1 to Length(S) do
    if S[I] = '|' then
        Inc(Count);
  Result := (Count >= 2) and ((Count mod 2) = 0);
end;

function NeutralizeStyleBars(const S: string): string;
var
  I: Integer;
begin
  if not LooksLikeStyleMarkup(S) then
      Exit(S);
  { U+2502 BOX DRAWINGS LIGHT VERTICAL: same ink as an ASCII bar, but the
    markup parser only keys on the ASCII character.  U+00A6 was too faint at
    the 8-9 px label sizes these pages use. }
  Result := S;
  I := 1;
  while I <= Length(Result) do
    if Result[I] = '|' then
      begin
        Result[I] := #226;
        Insert(#148, Result, I + 1);
        Insert(#130, Result, I + 2);
        Inc(I, 3);
      end
    else
        Inc(I);
end;

constructor TLearnCanvas.Create;
begin
  inherited Create;
  FEngine := TDrawEngine.Create;
  FEngine.ViewOptions := [];
  FRaster := TMRaster.Create;
  FWidth := 0;
  FHeight := 0;
  FBackground := RColor(14, 18, 26);
  FQueuedSinceFlush := False;
  FDesignW := 0;
  FDesignH := 0;
  FScale := 1;
  FTextScale := 1;
  FOffX := 0;
  FOffY := 0;
end;

destructor TLearnCanvas.Destroy;
begin
  DisposeObject(FRaster);
  DisposeObject(FEngine);
  inherited;
end;

function NewLearnCanvas: TLearnCanvas;
begin
  Result := TLearnCanvas.Create;
end;

{ Commit every queued vector command so the next direct pixel write or raster
  blit lands on top of them instead of below. }
procedure TLearnCanvas.Commit;
begin
  if FQueuedSinceFlush then
    begin
      FEngine.Flush;
      FQueuedSinceFlush := False;
    end;
end;

procedure TLearnCanvas.RecomputeViewport;
begin
  if (FDesignW > 0) and (FDesignH > 0) then
    begin
      FScale := Min(FWidth / FDesignW, FHeight / FDesignH);
      if FScale <= 0 then
          FScale := 1;
      FOffX := (FWidth - FDesignW * FScale) * 0.5;
      FOffY := (FHeight - FDesignH * FScale) * 0.5;
    end
  else
    begin
      FScale := 1;
      FOffX := 0;
      FOffY := 0;
    end;
end;

function TLearnCanvas.SX(const X: Double): Double;
begin
  Result := FOffX + X * FScale;
end;

function TLearnCanvas.SY(const Y: Double): Double;
begin
  Result := FOffY + Y * FScale;
end;

procedure TLearnCanvas.SetSize(const W, H: Integer);
begin
  SetSize(W, H, FBackground);
end;

procedure TLearnCanvas.SetSize(const W, H: Integer; const Bg: TRColor);
begin
  { A scene calls SetSize with its design size at the top of Build.  When the
    design space is active that call must not shrink the raster back. }
  if (FDesignW > 0) and (FDesignH > 0) and (W = FDesignW) and (H = FDesignH)
    and (FWidth > 0) then
      Exit;
  FWidth := Max(1, W);
  FHeight := Max(1, H);
  FBackground := Bg;
  RecomputeViewport;
  FRaster.SetSize(FWidth, FHeight, Bg);
  FEngine.Rasterization.SetWorkMemory(FRaster);
  FEngine.SetSize;
  FEngine.ViewOptions := [];
  FEngine.FillBox(FEngine.ScreenRect, DEColor(Bg));
  FQueuedSinceFlush := True;
end;

function TLearnCanvas.GetWidth: Integer;
begin
  Result := FWidth;
end;

function TLearnCanvas.GetHeight: Integer;
begin
  Result := FHeight;
end;

procedure TLearnCanvas.FillRect(const X1, Y1, X2, Y2: Double;
  const C: TRColor);
begin
  FEngine.FillBox(RectV2(SX(X1), SY(Y1), SX(X2), SY(Y2)), DEColor(C));
  FQueuedSinceFlush := True;
end;

procedure TLearnCanvas.LineF(const X1, Y1, X2, Y2: Double; const C: TRColor;
  const AntiAlias: Boolean);
begin
  FEngine.DrawLine(Vec2(SX(X1), SY(Y1)), Vec2(SX(X2), SY(Y2)), DEColor(C),
    Max(1.0, FScale));
  FQueuedSinceFlush := True;
end;

procedure TLearnCanvas.DrawText(const Text: string; const X, Y: Double;
  const Size: Integer; const C: TRColor);
var
  R: TRectV2;
  S: string;
  PSize: Integer;
begin
  { TDrawEngine reads a text with two or more |...| pairs as inline style
    markup; a single pipe is drawn literally.  The Learn pages use pipes as
    absolute-value bars ("|res|<=6"), which is an even count and would be eaten
    by the markup parser, so those are swapped for U+00A6 BROKEN BAR - visually
    identical, but the parser ignores it. }
  S := NeutralizeStyleBars(Text);
  if S = '' then
      Exit;
  PSize := Max(6, Round(Size * FScale * FTextScale));
  R := RectV2(SX(X), SY(Y), SX(X) + Max(64.0, FWidth - SX(X)),
    SY(Y) + Max(12.0, PSize * 2));
  FEngine.DrawText(S, PSize, R, DEColor(C), False, Vec2(0, 0), 0);
  FQueuedSinceFlush := True;
end;

procedure TLearnCanvas.DrawTextFit(const Text: string; const X, Y: Double;
  const Size: Integer; const RightEdge: Double; const C: TRColor);
var
  S: string;
  P: Integer;
  TW: Double;
begin
  if Text = '' then
      Exit;
  P := Size;
  while P > 12 do
    begin
      TW := TextSize(Text, P)[0];
      if X + TW <= RightEdge then
          Break;
      Dec(P);
    end;
  S := Text;
  TW := TextSize(S, P)[0];
  if X + TW > RightEdge then
    begin
      { Still too wide at the floor size: cut characters and keep the ellipsis
        inside the same budget. }
      while (Length(S) > 1) and (X + TextSize(S + '…', P)[0] > RightEdge) do
          Delete(S, Length(S), 1);
      S := S + '…';
    end;
  DrawText(S, X, Y, P, C);
end;

procedure TLearnCanvas.DrawRaster(const Source: TMRaster;
  const SrcRect, DestRect: TRectV2; const Bilinear: Boolean;
  const Alpha: Single);
var
  Dst: TRectV2;
begin
  { A direct raster blit must happen after all previously queued vector
    commands, otherwise a later flush repaints the cards over the image. }
  Commit;
  Dst := RectV2(SX(DestRect[0, 0]), SY(DestRect[0, 1]), SX(DestRect[1, 0]),
    SY(DestRect[1, 1]));
  Source.ProjectionTo(FRaster, SrcRect, Dst, Bilinear, Alpha);
end;

function TLearnCanvas.TextSize(const Text: string; const Size: Integer): TVec2;
var
  V: TDEVec;
begin
  V := FEngine.GetTextSize(Text, Max(6, Round(Size * FScale * FTextScale)));
  Result := Vec2(V[0] / FScale, V[1] / FScale);
end;

procedure TLearnCanvas.FillCircle(const Center: TVec2; const Radius: Double;
  const C: TRColor);
begin
  FEngine.FillEllipse(Vec2(SX(Center[0]), SY(Center[1])), Radius * FScale,
    DEColor(C));
  FQueuedSinceFlush := True;
end;

procedure TLearnCanvas.DrawCircle(const Center: TVec2; const Radius: Double;
  const C: TRColor);
begin
  FEngine.DrawEllipse(Vec2(SX(Center[0]), SY(Center[1])), Radius * FScale,
    DEColor(C));
  FQueuedSinceFlush := True;
end;

procedure TLearnCanvas.Flush;
begin
  FEngine.Flush;
  FQueuedSinceFlush := False;
end;

procedure TLearnCanvas.SaveToFile(const FileName: string);
begin
  Flush;
  { TMRaster picks the encoder from the extension (.png/.bmp/.jpg). }
  FRaster.SaveToFile(FileName);
end;

function TLearnCanvas.GetPixel(const X, Y: Integer): TRasterColor;
begin
  Commit;
  Result := FRaster.Pixel[X, Y];
end;

procedure TLearnCanvas.SetPixel(const X, Y: Integer; const Value: TRasterColor);
begin
  { Consecutive pixel writes must not flush again, so a thumbnail costs one
    flush, not ten thousand. }
  Commit;
  FRaster.Pixel[X, Y] := Value;
end;

end.
