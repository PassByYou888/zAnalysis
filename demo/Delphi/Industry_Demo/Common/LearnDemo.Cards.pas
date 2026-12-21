unit LearnDemo.Cards;

{

  Card plumbing for the desk demos.

  A desk demo is a header, a KPI strip, two or three dark cards, and a footer.
  The header, the KPI text and the footer are the same in every one of them, so
  they live here; what a card *draws* never does - every scene keeps its own
  drawing code, because that is the part that has to be different.

  A card is a TPaintBox bound to a scene method with the signature

      procedure(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);

  The binder renders at the box's current size into a bitmap and blits it on
  paint, re-rendering only when the size has changed.  A window resize therefore
  costs one render per card, and a WM_PAINT that is not a resize costs nothing.

}

{$DEFINE FPC_DELPHI_MODE}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.Types,
  Vcl.Graphics, Vcl.Controls, Vcl.ExtCtrls, Vcl.StdCtrls,
  Z.Core, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit;

type
  { A scene method that paints one card into the rectangle it is given. }
  TCardPaint = procedure(const Canvas: TLearnCanvas;
    const X, Y, W, H: Integer) of object;

  TDemoCard = class
  private
    FBox: TPaintBox;
    FTarget: TObject;
    FPaint: TCardPaint;
    FBitmap: TBitmap;
    FCanvas: TLearnCanvas;
    FColor: TRColor;
    FRenderMs: Double;
    FRenders: Integer;
    function PaintOf: TMethod;
  public
    constructor Create(const ABox: TPaintBox; const ATarget: TObject;
      const APaint: TCardPaint; const AColor: TRColor);
    destructor Destroy; override;
    { Render the scene into the bitmap at the box's size. }
    procedure Render;
    { Paint handler body: re-render if the size moved, then blit. }
    procedure Blit;
    property Box: TPaintBox read FBox;
    property CanvasOf: TLearnCanvas read FCanvas;
    property RenderMs: Double read FRenderMs;
    property Renders: Integer read FRenders;
    property CardColor: TRColor read FColor;
  end;

  TDemoCards = class
  private
    FItems: array of TDemoCard;
    function IndexOf(const ABox: TPaintBox): Integer;
  public
    destructor Destroy; override;
    function Add(const ABox: TPaintBox; const ATarget: TObject;
      const APaint: TCardPaint): TDemoCard; overload;
    function Add(const ABox: TPaintBox; const ATarget: TObject;
      const APaint: TCardPaint; const AColor: TRColor): TDemoCard; overload;
    { One WM_PAINT entry point for every card on the form. }
    function BlitFor(const ASender: TObject): Boolean;
    procedure RenderAll;
    function TotalMs: Double;
    function Count: Integer;
    function Item(const AIndex: Integer): TDemoCard;
    function SavePreview(const AIndex: Integer; const AFileName: string): Boolean;
  end;

{ KPI cell text in one call: caption, value, detail, and the colour of the
  value (green for good, red for bad, plain for neutral). }
procedure DemoKpi(const ACap, AVal, ADet: TLabel; const ACapText, AValText,
  ADetText: string; const AValColor: TRColor); overload;
procedure DemoKpi(const ACap, AVal, ADet: TLabel; const ACapText, AValText,
  ADetText: string); overload;

{ Footer line: the numbers a reader checks first, the render time, and what the
  last action did. }
procedure DemoStatus(const ALabel: TLabel; const AHead: string;
  const ARenderMs: Double; const ANote: string);

{ A CSV writer that always writes UTF-8 with CRLF and reports whether the file
  actually landed. }
function DemoWriteCsv(const AFileName: string; const ALines: array of string): Boolean;

implementation

uses
  System.IOUtils, LearnDemo.VclHost;

{ ------------------------------------------------------------------- helpers }

procedure DemoKpi(const ACap, AVal, ADet: TLabel; const ACapText, AValText,
  ADetText: string; const AValColor: TRColor); overload;
begin
  ACap.Caption := ACapText;
  AVal.Caption := AValText;
  AVal.Font.Color := AValColor;
  ADet.Caption := ADetText;
end;

procedure DemoKpi(const ACap, AVal, ADet: TLabel; const ACapText, AValText,
  ADetText: string); overload;
begin
  { Same dark ink as the card titles: a white value on a white card is a value
    nobody can read. }
  DemoKpi(ACap, AVal, ADet, ACapText, AValText, ADetText, RColor(32, 32, 32));
end;

procedure DemoStatus(const ALabel: TLabel; const AHead: string;
  const ARenderMs: Double; const ANote: string);
begin
  ALabel.Caption := Format('%s ／ %.0f ms ／ %s', [AHead, ARenderMs, ANote]);
end;

function DemoWriteCsv(const AFileName: string; const ALines: array of string): Boolean;
var
  Text: TStringList;
  I: Integer;
begin
  DemoEnsureDir(ExtractFilePath(AFileName));
  Text := TStringList.Create;
  try
    for I := Low(ALines) to High(ALines) do
      Text.Add(ALines[I]);
    Text.SaveToFile(AFileName, TEncoding.UTF8);
    Result := FileExists(AFileName);
  finally
    Text.Free;
  end;
end;

{ ---------------------------------------------------------------- TDemoCard }

constructor TDemoCard.Create(const ABox: TPaintBox; const ATarget: TObject;
  const APaint: TCardPaint; const AColor: TRColor);
begin
  inherited Create;
  FBox := ABox;
  FTarget := ATarget;
  FPaint := APaint;
  FColor := AColor;
  FBitmap := TBitmap.Create;
  FBitmap.PixelFormat := pf24bit;
  { The box keeps whatever OnPaint handler the form gave it: that handler routes
    back into BlitFor, and clearing it here would leave an empty box. }
end;

destructor TDemoCard.Destroy;
begin
  FCanvas.Free;
  FBitmap.Free;
  inherited Destroy;
end;

function TDemoCard.PaintOf: TMethod;
begin
  Result.Code := @FPaint;
  Result.Data := Pointer(FTarget);
end;

procedure TDemoCard.Render;
var
  W, H: Integer;
begin
  if FBox = nil then
      Exit;
  W := FBox.ClientWidth;
  H := FBox.ClientHeight;
  if (W <= 0) or (H <= 0) then
      Exit;
  if (FBitmap.Width <> W) or (FBitmap.Height <> H) then
    begin
      FBitmap.Width := W;
      FBitmap.Height := H;
    end;
  DemoRenderToBitmap(FCanvas, FPaint, FBitmap, W, H, FColor, FRenderMs);
  Inc(FRenders);
end;

procedure TDemoCard.Blit;
begin
  if (FBitmap.Width <> FBox.ClientWidth) or
     (FBitmap.Height <> FBox.ClientHeight) then
      Render;
  if FBitmap.Width > 0 then
      FBox.Canvas.Draw(0, 0, FBitmap)
  else
    begin
      FBox.Canvas.Brush.Color := FColor;
      FBox.Canvas.FillRect(FBox.ClientRect);
    end;
end;

{ ---------------------------------------------------------------- TDemoCards }

destructor TDemoCards.Destroy;
var
  I: Integer;
begin
  for I := 0 to High(FItems) do
      FItems[I].Free;
  FItems := nil;
  inherited Destroy;
end;

function TDemoCards.IndexOf(const ABox: TPaintBox): Integer;
var
  I: Integer;
begin
  for I := 0 to High(FItems) do
      if FItems[I].Box = ABox then
          Exit(I);
  Result := -1;
end;

function TDemoCards.Add(const ABox: TPaintBox; const ATarget: TObject;
  const APaint: TCardPaint): TDemoCard;
begin
  Result := Add(ABox, ATarget, APaint, VDemoPanel);
end;

function TDemoCards.Add(const ABox: TPaintBox; const ATarget: TObject;
  const APaint: TCardPaint; const AColor: TRColor): TDemoCard;
var
  N: Integer;
begin
  N := Length(FItems);
  SetLength(FItems, N + 1);
  FItems[N] := TDemoCard.Create(ABox, ATarget, APaint, AColor);
  Result := FItems[N];
end;

function TDemoCards.BlitFor(const ASender: TObject): Boolean;
var
  I: Integer;
begin
  Result := False;
  if not (ASender is TPaintBox) then
      Exit;
  I := IndexOf(TPaintBox(ASender));
  if I < 0 then
      Exit;
  FItems[I].Blit;
  Result := True;
end;

procedure TDemoCards.RenderAll;
var
  I: Integer;
begin
  for I := 0 to High(FItems) do
      FItems[I].Render;
end;

function TDemoCards.TotalMs: Double;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(FItems) do
      Result := Result + FItems[I].RenderMs;
end;

function TDemoCards.Count: Integer;
begin
  Result := Length(FItems);
end;

function TDemoCards.Item(const AIndex: Integer): TDemoCard;
begin
  if (AIndex >= 0) and (AIndex < Length(FItems)) then
      Result := FItems[AIndex]
  else
      Result := nil;
end;

function TDemoCards.SavePreview(const AIndex: Integer; const AFileName: string): Boolean;
var
  Card: TDemoCard;
begin
  Result := False;
  Card := Item(AIndex);
  if (Card = nil) or (Card.CanvasOf = nil) then
      Exit;
  DemoEnsureDir(ExtractFilePath(AFileName));
  Card.CanvasOf.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

end.
