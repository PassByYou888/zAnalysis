unit Z.DrawEngine.LCL.Image;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Controls, Graphics, ExtCtrls,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine;

type
  TDrawEngineLCLImage = class
  private
    FImage: TImage;
    FRasterization: TDrawEngine_Raster;
    FEngine: TDrawEngine;
    FView: TMRaster;
    FBitmap: Graphics.TBitmap;
    FWidth: Integer;
    FHeight: Integer;
    FLastError: string;
    FLastRenderOK: Boolean;
    FRenderCount: Integer;
    function GetBitmap: Graphics.TBitmap;
  public
    constructor Create(AImage: TImage);
    destructor Destroy; override;
    procedure Detach;
    procedure SetSize(AWidth, AHeight: Integer);
    procedure BeginFrame;
    procedure Render;
    property Image: TImage read FImage;
    property Bitmap: Graphics.TBitmap read GetBitmap;
    property Engine: TDrawEngine read FEngine;
    property Rasterization: TDrawEngine_Raster read FRasterization;
    property Width: Integer read FWidth;
    property Height: Integer read FHeight;
    property LastError: string read FLastError;
    property LastRenderOK: Boolean read FLastRenderOK;
    property RenderCount: Integer read FRenderCount;
  end;

implementation

constructor TDrawEngineLCLImage.Create(AImage: TImage);
begin
  if AImage = nil then
    raise Exception.Create('image is nil');
  inherited Create;
  FImage := AImage;
  FRasterization := TDrawEngine_Raster.Create;
  FEngine := FRasterization.Engine;
  FEngine.ViewOptions := [];
  FView := TMRaster.Create;
  FBitmap := nil;
  FLastError := '';
  FLastRenderOK := True;
  FRenderCount := 0;
  FWidth := FImage.Width;
  FHeight := FImage.Height;
  if (FWidth < 1) or (FHeight < 1) then
  begin
    FWidth := 320;
    FHeight := 240;
  end;
  SetSize(FWidth, FHeight);
end;

destructor TDrawEngineLCLImage.Destroy;
begin
  Detach;
  FEngine := nil;
  FRasterization.Free;
  FRasterization := nil;
  FView.Free;
  FView := nil;
  inherited Destroy;
end;

procedure TDrawEngineLCLImage.Detach;
begin
  if FImage <> nil then
    FImage.Invalidate;
  FImage := nil;
  FBitmap := nil;
end;

function TDrawEngineLCLImage.GetBitmap: Graphics.TBitmap;
begin
  if FImage = nil then
    Result := nil
  else
    Result := FImage.Picture.Bitmap;
end;

procedure TDrawEngineLCLImage.SetSize(AWidth, AHeight: Integer);
var
  LBitmap: Graphics.TBitmap;
  LStride: PtrUInt;
begin
  if AWidth < 1 then
    AWidth := 1;
  if AHeight < 1 then
    AHeight := 1;
  FWidth := AWidth;
  FHeight := AHeight;
  if FImage = nil then
    Exit;
  LBitmap := FImage.Picture.Bitmap;
  LBitmap.PixelFormat := pf32bit;
  if (LBitmap.Width <> FWidth) or (LBitmap.Height <> FHeight) then
    LBitmap.SetSize(FWidth, FHeight);
  if LBitmap.PixelFormat <> pf32bit then
    LBitmap.PixelFormat := pf32bit;
  LStride := LBitmap.RawImage.Description.BytesPerLine;
  if LStride <> PtrUInt(FWidth) * 4 then
    raise Exception.CreateFmt('image bitmap stride %d is not packed width %d', [LStride, FWidth * 4]);
  if LBitmap.RawImage.Data = nil then
    raise Exception.Create('image bitmap raw data is nil');
  FBitmap := LBitmap;
  FView.SetWorkMemory(False, LBitmap.RawImage.Data, FWidth, FHeight);
  FRasterization.SetWorkMemory(FView);
  FEngine.SetSize(FWidth, FHeight);
end;

procedure TDrawEngineLCLImage.BeginFrame;
begin
  if FImage = nil then
  begin
    FLastRenderOK := False;
    FLastError := 'image is nil';
    Exit;
  end;
  if (FWidth < 1) or (FHeight < 1) then
  begin
    FLastRenderOK := False;
    FLastError := 'size is empty';
    Exit;
  end;
  SetSize(FWidth, FHeight);
  FEngine.SetDrawBounds(FWidth, FHeight);
end;

procedure TDrawEngineLCLImage.Render;
var
  LBitmap: Graphics.TBitmap;
  LStride: PtrUInt;
begin
  if FImage = nil then
  begin
    FLastRenderOK := False;
    FLastError := 'image is nil';
    Exit;
  end;
  if (FWidth < 1) or (FHeight < 1) then
  begin
    FLastRenderOK := False;
    FLastError := 'size is empty';
    Exit;
  end;
  LBitmap := FImage.Picture.Bitmap;
  LBitmap.BeginUpdate(False);
  try
    LBitmap.PixelFormat := pf32bit;
    if (LBitmap.Width <> FWidth) or (LBitmap.Height <> FHeight) then
      LBitmap.SetSize(FWidth, FHeight);
    LStride := LBitmap.RawImage.Description.BytesPerLine;
    if LStride <> PtrUInt(FWidth) * 4 then
      raise Exception.CreateFmt('image bitmap stride %d is not packed width %d', [LStride, FWidth * 4]);
    if LBitmap.RawImage.Data = nil then
      raise Exception.Create('image bitmap raw data is nil');
    FBitmap := LBitmap;
    FView.SetWorkMemory(False, LBitmap.RawImage.Data, FWidth, FHeight);
    FRasterization.SetWorkMemory(FView);
    FEngine.SetSize(FWidth, FHeight);
    FEngine.Flush;
    LBitmap.EndUpdate(False);
    FImage.Invalidate;
    FLastRenderOK := True;
    Inc(FRenderCount);
  except
    on E: Exception do
    begin
      FLastRenderOK := False;
      FLastError := E.ClassName + ': ' + E.Message;
      try
        LBitmap.EndUpdate(False);
      except
      end;
    end;
  end;
end;

end.
