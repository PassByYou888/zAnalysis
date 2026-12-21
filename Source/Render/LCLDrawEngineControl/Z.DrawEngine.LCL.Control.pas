unit Z.DrawEngine.LCL.Control;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, LResources, Controls, Graphics, ExtCtrls,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine;

type
  TDrawEngineLCLBitmap = class(TDrawEngine_Raster)
  private
    FBitmap: Graphics.TBitmap;
    FLastError: string;
    FLastFlushOK: Boolean;
    FFlushCount: Integer;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure Flush; override;
    procedure PrepareBitmap(AWidth, AHeight: Integer);
    property Bitmap: Graphics.TBitmap read FBitmap;
    property LastError: string read FLastError;
    property LastFlushOK: Boolean read FLastFlushOK;
    property FlushCount: Integer read FFlushCount;
  end;

  TDrawEngineLCLControl = class(TCustomControl)
  private
    FDrawEngine: TDrawEngineLCLBitmap;
    FEngine: TDrawEngine;
    function GetBitmap: Graphics.TBitmap;
    function GetLastError: string;
    function GetLastFlushOK: Boolean;
    function GetFlushCount: Integer;
  protected
    procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure BeginFrame;
    procedure Render;
    procedure PaintToCanvas(ACanvas: TCanvas);
    property Engine: TDrawEngine read FEngine;
    property Rasterization: TDrawEngineLCLBitmap read FDrawEngine;
    property Bitmap: Graphics.TBitmap read GetBitmap;
    property LastError: string read GetLastError;
    property LastFlushOK: Boolean read GetLastFlushOK;
    property FlushCount: Integer read GetFlushCount;
  published
    property Align;
    property Anchors;
    property Color;
  end;

procedure Register;

implementation

constructor TDrawEngineLCLBitmap.Create;
begin
  inherited Create;
  FBitmap := Graphics.TBitmap.Create;
  FBitmap.PixelFormat := pf32bit;
  FBitmap.SetSize(1, 1);
  FLastError := '';
  FLastFlushOK := True;
  FFlushCount := 0;
end;

destructor TDrawEngineLCLBitmap.Destroy;
begin
  FBitmap.Free;
  FBitmap := nil;
  inherited Destroy;
end;

procedure TDrawEngineLCLBitmap.PrepareBitmap(AWidth, AHeight: Integer);
begin
  if AWidth < 1 then
    AWidth := 1;
  if AHeight < 1 then
    AHeight := 1;
  if (FBitmap.Width <> AWidth) or (FBitmap.Height <> AHeight) then
  begin
    FBitmap.PixelFormat := pf32bit;
    FBitmap.SetSize(AWidth, AHeight);
  end;
  if FBitmap.PixelFormat <> pf32bit then
    FBitmap.PixelFormat := pf32bit;
  if (Memory.Width <> AWidth) or (Memory.Height <> AHeight) then
    SetSize(DERect(0, 0, AWidth, AHeight));
end;

procedure TDrawEngineLCLBitmap.Flush;
var
  i: Integer;
  LData: PByte;
  LStride: PtrUInt;
  LUpdateStarted: Boolean;
begin
  Inc(FFlushCount);
  FLastError := '';
  if Memory.Width < 1 then
  begin
    FLastFlushOK := False;
    FLastError := 'raster width is empty';
    Exit;
  end;
  if Memory.Height < 1 then
  begin
    FLastFlushOK := False;
    FLastError := 'raster height is empty';
    Exit;
  end;
  LUpdateStarted := False;
  try
    if (FBitmap.Width <> Memory.Width) or (FBitmap.Height <> Memory.Height) then
      PrepareBitmap(Memory.Width, Memory.Height);
    FBitmap.BeginUpdate(False);
    LUpdateStarted := True;
    FBitmap.PixelFormat := pf32bit;
    LStride := FBitmap.RawImage.Description.BytesPerLine;
    if LStride <> PtrUInt(Memory.Width) * 4 then
      raise Exception.CreateFmt('bitmap stride %d is not packed width %d', [LStride, Memory.Width * 4]);
    LData := PByte(FBitmap.RawImage.Data);
    if LData = nil then
      raise Exception.Create('bitmap raw data is nil');
    for i := 0 to Memory.Height - 1 do
      CopyPtr(Memory.ScanLine[i], LData + PtrUInt(i) * LStride, Memory.Width * 4);
    FBitmap.EndUpdate(False);
    LUpdateStarted := False;
    FLastFlushOK := True;
  except
    on E: Exception do
    begin
      FLastFlushOK := False;
      FLastError := E.ClassName + ': ' + E.Message;
      if LUpdateStarted then
        try
          FBitmap.EndUpdate(False);
        except
        end;
    end;
  end;
end;

constructor TDrawEngineLCLControl.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csOpaque];
  DoubleBuffered := True;
  ParentDoubleBuffered := False;
  FDrawEngine := TDrawEngineLCLBitmap.Create;
  FEngine := FDrawEngine.Engine;
  FEngine.ViewOptions := [];
end;

destructor TDrawEngineLCLControl.Destroy;
begin
  FEngine := nil;
  FDrawEngine.Free;
  FDrawEngine := nil;
  inherited Destroy;
end;

function TDrawEngineLCLControl.GetBitmap: Graphics.TBitmap;
begin
  Result := FDrawEngine.Bitmap;
end;

function TDrawEngineLCLControl.GetLastError: string;
begin
  Result := FDrawEngine.LastError;
end;

function TDrawEngineLCLControl.GetLastFlushOK: Boolean;
begin
  Result := FDrawEngine.LastFlushOK;
end;

function TDrawEngineLCLControl.GetFlushCount: Integer;
begin
  Result := FDrawEngine.FlushCount;
end;

procedure TDrawEngineLCLControl.Paint;
begin
  PaintToCanvas(Canvas);
end;

procedure TDrawEngineLCLControl.PaintToCanvas(ACanvas: TCanvas);
var
  W, H: Integer;
begin
  if ACanvas = nil then
    Exit;
  W := FDrawEngine.Bitmap.Width;
  H := FDrawEngine.Bitmap.Height;
  ACanvas.Brush.Color := Color;
  ACanvas.FillRect(Rect(0, 0, W, H));
  if (W > 0) and (H > 0) then
    ACanvas.Draw(0, 0, FDrawEngine.Bitmap);
end;

procedure TDrawEngineLCLControl.BeginFrame;
var
  W, H: Integer;
begin
  W := ClientWidth;
  H := ClientHeight;
  if (W < 1) or (H < 1) then
    Exit;
  FDrawEngine.PrepareBitmap(W, H);
  FEngine.SetDrawBounds(W, H);
end;

procedure TDrawEngineLCLControl.Render;
var
  W, H: Integer;
begin
  W := ClientWidth;
  H := ClientHeight;
  if (W < 1) or (H < 1) then
  begin
    Invalidate;
    Exit;
  end;
  FDrawEngine.PrepareBitmap(W, H);
  FEngine.SetSize(W, H);
  FEngine.Flush;
  Invalidate;
end;

procedure Register;
begin
  RegisterComponents('Z DrawEngine LCL', [TDrawEngineLCLControl]);
end;

end.
