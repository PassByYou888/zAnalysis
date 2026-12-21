program gdiprobe;

{ Is the GDI text backend alive?  Measures Latin and CJK (built from code points,
  so the answer cannot depend on how this file was saved), paints through the
  layer funnel, and writes a raster for the eye.  Also traces the teardown. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Math, Windows,
  Z.Core, Z.Geometry2D, Z.MemoryRaster, Z.DrawEngine,
  Z.DrawEngine.UI.Types, Z.DrawEngine.UI.Theme, Z.DrawEngine.UI.Core,
  ZUIDemo.GDIText;

function CjkSample: string;
begin
  { 中文输入测试 }
  Result := UTF8Encode(WideString(
    WideChar($4E2D) + WideChar($6587) + WideChar($8F93) +
    WideChar($5165) + WideChar($6D4B) + WideChar($8BD5)));
end;

var
  Rd: TGDITextRenderer;
  W, H, T: TDEFloat;
  D: TDrawEngine;
  Ras: TMRaster;
  S: string;
begin
  Rd := TGDITextRenderer.Create;
  WriteLn('font = ', Rd.FontName);
  UITextRenderer := Rd;

  S := 'Hello UI 12 pt';
  if Rd.Measure(S, 16, W, H, T) then
      WriteLn(Format('latin w=%.2f ink=%.2f top=%.2f', [W, H, T]))
  else
      WriteLn('latin MEASURE FAILED');

  S := CjkSample;
  if Rd.Measure(S, 16, W, H, T) then
      WriteLn(Format('cjk   w=%.2f ink=%.2f top=%.2f', [W, H, T]))
  else
      WriteLn('cjk   MEASURE FAILED');

  Ras := TMRaster.Create;
  Ras.SetSize(420, 60, RColor(15, 20, 28));
  D := TDrawEngine.Create;
  D.Rasterization.SetWorkMemory(Ras);
  D.SetSize;
  D.ViewOptions := [];

  UIDrawTextLeft(D, UIRect(8, 6, 412, 24), 'Hello UI 12 pt, CJK below', 16,
    DEColor(0.93, 0.95, 0.98, 1));
  UIDrawTextLeft(D, UIRect(8, 32, 412, 24), CjkSample, 16,
    DEColor(0.93, 0.95, 0.98, 1));
  D.Flush;
  Ras.SaveToFile('C:\swtest\d64\gdiprobe.png');
  WriteLn('builds=', Rd.Builds, ' sheets=', Rd.SheetCount);

  WriteLn('set nil, refcount does the rest');
  UITextRenderer := nil;
  WriteLn('nil done');
  D.Free;
  Ras.Free;
  WriteLn('done');
end.
