program gdigdi;

{ Is bare GDI rendering into a DIB working here?  Prints the coverage histogram
  for one string, then the same via the DIB section. }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Windows;

var
  f: HFONT;
  lf: TLogFontW;
  dc, mem: HDC;
  bmi: TBitmapInfo;
  bits: Pointer;
  bmp, oldBmp: HBITMAP;
  oldFont: HGDIOBJ;
  x, y, cov, nz, mx: Integer;
  row: PRGBQuad;
  u: UnicodeString;
begin
  u := 'Hello 中文';
  FillChar(lf, SizeOf(lf), 0);
  lf.lfHeight := -16;
  lf.lfWeight := FW_NORMAL;
  lf.lfCharSet := DEFAULT_CHARSET;
  lf.lfQuality := ANTIALIASED_QUALITY;
  lstrcpynW(lf.lfFaceName, 'Microsoft YaHei UI', LF_FACESIZE);
  f := CreateFontIndirectW(lf);
  WriteLn('font handle = ', IntToHex(f, 8));
  if f <> 0 then
    begin
      GetTextFaceW(f, LF_FACESIZE, @lf.lfFaceName[0]);
      WriteLn('face = ', string(WideString(PWideChar(@lf.lfFaceName[0]))));
    end;

  dc := CreateCompatibleDC(0);
  FillChar(bmi, SizeOf(bmi), 0);
  bmi.bmiHeader.biSize := SizeOf(TBitmapInfoHeader);
  bmi.bmiHeader.biWidth := 200;
  bmi.bmiHeader.biHeight := -40;
  bmi.bmiHeader.biPlanes := 1;
  bmi.bmiHeader.biBitCount := 32;
  bmi.bmiHeader.biCompression := BI_RGB;
  bmp := CreateDIBSection(dc, bmi, DIB_RGB_COLORS, bits, 0, 0);
  WriteLn('dib = ', IntToHex(bmp, 8), ' bits = ', IntToHex(PtrUInt(bits), 8));
  oldBmp := SelectObject(dc, bmp);
  FillChar(bits^, 200 * 40 * 4, 0);
  SetBkMode(dc, TRANSPARENT);
  SetTextColor(dc, RGB(255, 255, 255));
  oldFont := SelectObject(dc, f);
  WriteLn('textout = ', TextOutW(dc, 2, 2, PWideChar(u), Length(u)));
  GdiFlush;

  nz := 0;
  mx := 0;
  for y := 0 to 39 do
    begin
      row := PRGBQuad(PByte(bits) + PtrUInt(y * 200 * 4));
      for x := 0 to 199 do
        begin
          cov := row.rgbRed;
          if cov > 0 then
            begin
              Inc(nz);
              if cov > mx then
                  mx := cov;
            end;
        end;
    end;
  WriteLn('nonzero = ', nz, '  max = ', mx);

  SelectObject(dc, oldFont);
  SelectObject(dc, oldBmp);
  DeleteObject(bmp);
  DeleteDC(dc);
  if f <> 0 then
      DeleteObject(f);
end.
