program gdigdi3;

{ Which DIB orientation / font combination lets GDI text land? }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Windows;

var
  dc: HDC;
  bmi: TBitmapInfo;
  bits: Pointer;
  bmp, oldBmp: HBITMAP;
  x, y, nz, mx: Integer;
  row: PRGBQuad;
  r: TRect;
  lf: TLogFontW;
  f: HFONT;
  oldFont: HGDIOBJ;
  stride: Integer;

procedure Run(TopDown: Boolean; BitCount: Integer; WithFont: Boolean);
var
  W, H: Integer;
begin
  W := 120;
  H := 24;
  dc := CreateCompatibleDC(0);
  FillChar(bmi, SizeOf(bmi), 0);
  bmi.bmiHeader.biSize := SizeOf(TBitmapInfoHeader);
  bmi.bmiHeader.biWidth := W;
  if TopDown then
      bmi.bmiHeader.biHeight := -H
  else
      bmi.bmiHeader.biHeight := H;
  bmi.bmiHeader.biPlanes := 1;
  bmi.bmiHeader.biBitCount := BitCount;
  bmi.bmiHeader.biCompression := BI_RGB;
  bmp := CreateDIBSection(dc, bmi, DIB_RGB_COLORS, bits, 0, 0);
  oldBmp := SelectObject(dc, bmp);
  stride := W * (BitCount div 8);
  FillChar(bits^, stride * H, 0);
  SetBkMode(dc, TRANSPARENT);
  SetTextColor(dc, RGB(255, 255, 255));
  if WithFont then
    begin
      FillChar(lf, SizeOf(lf), 0);
      lf.lfHeight := -16;
      lf.lfCharSet := DEFAULT_CHARSET;
      lf.lfQuality := ANTIALIASED_QUALITY;
      lstrcpynW(lf.lfFaceName, 'Microsoft YaHei UI', LF_FACESIZE);
      f := CreateFontIndirectW(lf);
      oldFont := SelectObject(dc, f);
    end
  else
      oldFont := 0;

  r.Left := 0;
  r.Top := 0;
  r.Right := W;
  r.Bottom := H;
  DrawTextW(dc, PWideChar(WideString('Hello 中文')), -1, r,
    DT_LEFT or DT_TOP or DT_SINGLELINE or DT_NOPREFIX);
  GdiFlush;

  nz := 0;
  mx := 0;
  for y := 0 to H - 1 do
    begin
      row := PRGBQuad(PByte(bits) + PtrUInt(y * stride));
      for x := 0 to (stride div 4) - 1 do
          if row[x].rgbRed + row[x].rgbGreen + row[x].rgbBlue > 0 then
            begin
              Inc(nz);
              if row[x].rgbGreen > mx then
                  mx := row[x].rgbGreen;
            end;
    end;
  WriteLn(Format('topdown=%s bits=%d font=%s -> pixels=%d max=%d',
    [BoolToStr(TopDown, True), BitCount, BoolToStr(WithFont, True), nz, mx]));

  if WithFont then
    begin
      SelectObject(dc, oldFont);
      DeleteObject(f);
    end;
  SelectObject(dc, oldBmp);
  DeleteObject(bmp);
  DeleteDC(dc);
end;

begin
  Run(True, 32, False);
  Run(True, 32, True);
  Run(False, 32, True);
  Run(True, 24, True);
end.
