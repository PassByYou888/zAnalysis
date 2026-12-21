program gdigdi2;

{ Two questions: can GDI reach this DIB at all (PatBlt), and does DrawTextW land
  where TextOutW did not? }

{$MODE DELPHI}{$H+}

uses
  SysUtils, Windows;

var
  dc: HDC;
  bmi: TBitmapInfo;
  bits: Pointer;
  bmp, oldBmp: HBITMAP;
  x, y, nz: Integer;
  row: PRGBQuad;
  r: TRect;
  b: HBRUSH;
begin
  dc := CreateCompatibleDC(0);
  FillChar(bmi, SizeOf(bmi), 0);
  bmi.bmiHeader.biSize := SizeOf(TBitmapInfoHeader);
  bmi.bmiHeader.biWidth := 60;
  bmi.bmiHeader.biHeight := -20;
  bmi.bmiHeader.biPlanes := 1;
  bmi.bmiHeader.biBitCount := 32;
  bmi.bmiHeader.biCompression := BI_RGB;
  bmp := CreateDIBSection(dc, bmi, DIB_RGB_COLORS, bits, 0, 0);
  oldBmp := SelectObject(dc, bmp);
  FillChar(bits^, 60 * 20 * 4, 0);

  { 1. can GDI write to the surface? }
  b := CreateSolidBrush(RGB(0, 0, 255));
  r.Left := 0; r.Top := 0; r.Right := 30; r.Bottom := 10;
  FillRect(dc, r, b);
  DeleteObject(b);
  GdiFlush;
  nz := 0;
  for y := 0 to 19 do
    begin
      row := PRGBQuad(PByte(bits) + PtrUInt(y * 60 * 4));
      for x := 0 to 59 do
          if (row.rgbBlue > 0) then
              Inc(nz);
    end;
  WriteLn('fillrect pixels = ', nz);

  { 2. DrawTextW with an explicit rect }
  FillChar(bits^, 60 * 20 * 4, 0);
  SetBkMode(dc, TRANSPARENT);
  SetTextColor(dc, RGB(255, 255, 255));
  r.Left := 0; r.Top := 0; r.Right := 60; r.Bottom := 20;
  WriteLn('drawtext = ', DrawTextW(dc, PWideChar(WideString('Hi 中')), -1, r,
    DT_LEFT or DT_TOP or DT_SINGLELINE or DT_NOPREFIX));
  GdiFlush;
  nz := 0;
  for y := 0 to 19 do
    begin
      row := PRGBQuad(PByte(bits) + PtrUInt(y * 60 * 4));
      for x := 0 to 59 do
          if row.rgbRed > 0 then
              Inc(nz);
    end;
  WriteLn('drawtext pixels = ', nz);

  SelectObject(dc, oldBmp);
  DeleteObject(bmp);
  DeleteDC(dc);
end.
