unit LearnDemo.Cards;

{

  Card plumbing for the desk demos (LCL).

  Ported from S:\Industry_Demo\Common\LearnDemo.Cards.pas.

  A desk demo is a header, a KPI strip, two or three dark cards, and a footer.
  The header, the KPI text and the footer are the same in every one of them, so
  they live here; what a card *draws* never does - every scene keeps its own
  drawing code, because that is the part that has to be different.

  A card is a TPaintBox bound to a scene method with the signature

      procedure(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);

  The binder renders at the box's current size into a bitmap and blits it on
  paint, re-rendering only when the size has changed.  A window resize therefore
  costs one render per card, and a WM_PAINT that is not a resize costs nothing.

  Port notes:
    * the Delphi version goes through LearnDemo.VclHost.DemoRenderToBitmap with a
      TMethod pair.  On fpc a method pointer variable already carries its Self,
      so the card simply calls FPaint(...) and there is no method-table poking;
    * the canvas is created on the first render, not in the constructor: a card
      whose paint box is still 0x0 must not allocate a raster;
    * the KPI and CSV helpers are here for the same reason as on Delphi - one
      place decides that a value colour is dark ink and that a CSV is UTF-8 with
      a BOM and CRLF.

}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types,
  Graphics, Controls, ExtCtrls, StdCtrls,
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
    FBitmap: Graphics.TBitmap;
    FCanvas: TLearnCanvas;
    FColor: TRColor;
    FRenderMs: Double;
    FRenders: Integer;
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

{ A CSV writer that always writes UTF-8 with a BOM and CRLF, and reports whether
  the file actually landed.  The TStrings form is the one to use from a unit that
  is compiled in objfpc mode: there `Lines := Lines + [...]` does not exist, so
  the text has to be accumulated in a list first.  Both forms share one writer. }
function DemoWriteCsv(const AFileName: string; const ALines: array of string): Boolean;
function DemoWriteCsv(const AFileName: string; const ALines: TStrings): Boolean;

implementation

uses
  { RasterToBitmap lives with the window host helpers, which are the only place
    that knows how to turn a Z raster into a pf24bit bitmap.  Cards is a UI unit
    already, so pulling Forms in through the host costs nothing. }
  IndustryDemo.Host;

{ ------------------------------------------------------------------- helpers }

procedure DemoKpi(const ACap, AVal, ADet: TLabel; const ACapText, AValText,
  ADetText: string; const AValColor: TRColor); overload;
begin
  ACap.Caption := ACapText;
  AVal.Caption := AValText;
  { TRColor is a $NNBBGGRR integer, which is what TColor already is on the LCL
    win32 widgetset, so the assign is direct - no colour translation table. }
  AVal.Font.Color := TColor(AValColor);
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

function DemoWriteCsv(const AFileName: string; const ALines: TStrings): Boolean;
var
  Bom: array[0..2] of Byte;
  Utf8: UTF8String;
  Stream: TFileStream;
begin
  { utf-8 with a BOM, written by hand: fpc's TStrings.SaveToFile takes no
    encoding parameter.  The BOM is what makes Excel read the Chinese columns;
    the list itself is joined with CRLF because that is what a CSV on Windows
    wants.  Encode once into Utf8 - calling UTF8Encode twice in one statement
    writes the length of one buffer from another. }
  Result := False;
  Bom[0] := $EF;
  Bom[1] := $BB;
  Bom[2] := $BF;
  Utf8 := UTF8Encode(ALines.Text);
  Stream := TFileStream.Create(AFileName, fmCreate);
  try
    Stream.WriteBuffer(Bom, 3);
    if Utf8 <> '' then
        Stream.WriteBuffer(PChar(Utf8)^, Length(Utf8));
  finally
    Stream.Free;
  end;
  Result := FileExists(AFileName);
end;

function DemoWriteCsv(const AFileName: string; const ALines: array of string): Boolean;
var
  Text: TStringList;
  I: Integer;
begin
  Text := TStringList.Create;
  try
    for I := Low(ALines) to High(ALines) do
        Text.Add(ALines[I]);
    Result := DemoWriteCsv(AFileName, Text);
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
  FBitmap := Graphics.TBitmap.Create;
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

procedure TDemoCard.Render;
var
  W, H: Integer;
  Ms: QWord;
begin
  if (FBox = nil) or not Assigned(FPaint) then
      Exit;
  W := FBox.ClientWidth;
  H := FBox.ClientHeight;
  if (W <= 0) or (H <= 0) then
      Exit;
  if FCanvas = nil then
    begin
      FCanvas := NewLearnCanvas;
      { The GDI text path: without it the chart letters come out of the bitmap
        font and lose every thin punctuation mark. }
      FCanvas.NativeText := True;
      FCanvas.FontFace := 'Microsoft YaHei UI';
    end;
  if (FBitmap.Width <> W) or (FBitmap.Height <> H) then
    begin
      FBitmap.Width := W;
      FBitmap.Height := H;
    end;
  Ms := GetTickCount64;
  FCanvas.SetSize(W, H, FColor);
  FPaint(FCanvas, 0, 0, W, H);
  FCanvas.Flush;
  RasterToBitmap(FCanvas, FBitmap);
  FRenderMs := GetTickCount64 - Ms;
  Inc(FRenders);
end;

procedure TDemoCard.Blit;
begin
  if (FBitmap = nil) or (FBox = nil) then
      Exit;
  if (FBitmap.Width <> FBox.ClientWidth) or
     (FBitmap.Height <> FBox.ClientHeight) then
      Render;
  if FBitmap.Width > 0 then
      FBox.Canvas.Draw(0, 0, FBitmap)
  else
    begin
      FBox.Canvas.Brush.Color := TColor(FColor);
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
  Card.CanvasOf.SaveToFile(AFileName);
  Result := FileExists(AFileName);
end;

end.
