unit _664_CvTool_ColorSpacesPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  HSV and HLS are two ways to spell the same colour; this page measures what
  actually survives the trip. The board is built in HSV so the true hue is
  known exactly, converted to RGB by the library, and then read back. }


{
  Ported from S:\CVTool_Demo\_664_CvTool_ColorSpaces\CV664Page.pas.  What changed:
    * the unit name carries the demo prefix, as every file in the ported tree
      must (folder / .lpi / .lpr / page unit all share one name);
    * System.* RTL prefixes -> plain FPC unit names;
    * the FPC_DELPHI_MODE define is gone: it belongs to the library sources,
      which pull it in through Z.Define.inc, not to a demo page.
  Algorithms, knobs, captions and metrics are unchanged unless noted below.
}

{$MODE DELPHI}{$H+}

interface

uses
  SysUtils, Classes, Math, Types,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Color,
  Z.MemoryRaster.CVTOOL.HLS;

type
  TCV664Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

var
  { Live values: the hue range the byte carries, and the top of the V ramp. }
  G664HRange: Integer;
  G664VTop: Integer;

procedure TCV664Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
  N: Integer;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'HRANGE') then
    begin
      { The library accepts 180 or 256 only; anything else snaps to the nearer. }
      N := EnsureRange(StrToIntDef(V, 180), 180, 256);
      if N < 218 then
          G664HRange := 180
      else
          G664HRange := 256;
    end
  else if SameText(Name, 'VTOP') then
    G664VTop := EnsureRange(StrToIntDef(V, 255), 80, 255);
end;

const
  BW = 320;
  BH = 240;

{ ---- helpers ------------------------------------------------------------ }

procedure ClearPatch(const Dst: TMRaster);
var
  X, Y: Integer;
begin
  for Y := 0 to Dst.Height - 1 do
    for X := 0 to Dst.Width - 1 do
        Dst.Pixel[X, Y] := CvBgDeep;
end;

procedure Frame(const Dst: TMRaster; const X0, Y0, W, H: Integer);
var
  X, Y: Integer;
begin
  for X := X0 - 1 to X0 + W do
    begin
      Dst.Pixel[X, Y0 - 1] := CvBorder;
      Dst.Pixel[X, Y0 + H] := CvBorder;
    end;
  for Y := Y0 to Y0 + H - 1 do
    begin
      Dst.Pixel[X0 - 1, Y] := CvBorder;
      Dst.Pixel[X0 + W, Y] := CvBorder;
    end;
end;

procedure BlitPlane(const Dst: TMRaster; const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY, V: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          V := Src.Pixel[PX, PY];
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

procedure BlitColor(const Dst: TMRaster; const Src: TMRaster;
  const X0, Y0, W, H: Integer);
var
  X, Y, PX, PY: Integer;
begin
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          Dst.Pixel[X0 + X, Y0 + Y] := Src.Pixel[PX, PY];
        end;
    end;
  Frame(Dst, X0, Y0, W, H);
end;

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1: Integer;
  MaxV: Double;
begin
  MaxV := 0;
  for I := 0 to High(Values) do
    if Values[I] > MaxV then
        MaxV := Values[I];
  if MaxV <= 0 then
      MaxV := 1;
  for X := FirstX - 5 to FirstX + High(Values) * StepX + BarW + 5 do
      Dst.Pixel[X, Base + 1] := CvGrid;
  for I := 0 to High(Values) do
    begin
      HH := Round(Values[I] * (Height - 1) / MaxV);
      if HH < 1 then
          HH := 1;
      X1 := FirstX + I * StepX;
      for Y := Base - HH to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      if Digits >= 0 then
          Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ Hue is circular: 179 and 0 are neighbours. }
function HueErr(const A, B, HRange: Integer): Integer;
begin
  Result := Abs(A - B);
  if Result > HRange div 2 then
      Result := HRange - Result;
end;

function Chan(const C: TRColor; const I: Integer): Integer;
begin
  case I of
    0: Result := TRColorEntry(C).R;
    1: Result := TRColorEntry(C).G;
  else
    Result := TRColorEntry(C).B;
  end;
end;

{ ---- the board ---------------------------------------------------------- }

{ Three bands: a full hue sweep at full saturation, the same hue with a value
  ramp, and a grey ramp with no saturation at all. Fed to HSVToRaster so the
  RGB downstream is the library output rather than a hand written formula. }
function BuildHSV(const HRange, VTop: Integer): TMRaster;
var
  R: TMRaster;
  X, Y, H, S, V: Integer;
begin
  R := TMRaster.Create;
  R.SetSize(BW, BH);
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        H := X * HRange div BW;
        if H >= HRange then
            H := HRange - 1;
        if Y < 80 then
          begin
            S := 255;
            V := 200;
          end
        else if Y < 160 then
          begin
            S := 255;
            V := 40 + (VTop - 40) * X div (BW - 1);
          end
        else
          begin
            { A grey pixel has no hue to store, so write the zero the library
              itself would read back; otherwise the grey band would invent a
              hue error that no real conversion produces. }
            H := 0;
            S := 0;
            V := 40 + (VTop - 40) * X div (BW - 1);
          end;
        R.Pixel[X, Y] := RColor(H, S, V);
      end;
  Result := R;
end;

{ ---- card 1: the three channels ----------------------------------------- }

procedure BuildTripleCard(const Page: TCVPage; const Hsv: TMRaster;
  const Src: TMRaster; const Patch: TMRaster);
var
  Hp, Sp, Vp: TRasterPlane8;
  X, Y, C, HMax, Lev, Last: Integer;
begin
  Hp := TRasterPlane8.Create; Sp := TRasterPlane8.Create;
  Vp := TRasterPlane8.Create;
  try
    Hp.SetSize(BW, BH, 0); Sp.SetSize(BW, BH, 0); Vp.SetSize(BW, BH, 0);
    HMax := 0; Lev := 0; Last := -1;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          Hp.Pixel[X, Y] := Chan(Hsv.Pixel[X, Y], 0) * 255 div G664HRange;
          Sp.Pixel[X, Y] := Chan(Hsv.Pixel[X, Y], 1);
          Vp.Pixel[X, Y] := Chan(Hsv.Pixel[X, Y], 2);
          C := Chan(Hsv.Pixel[X, Y], 0);
          if C > HMax then HMax := C;
          if (Y = 0) and (C <> Last) then
            begin
              Inc(Lev);
              Last := C;
            end;
        end;
    Page.AddMetric('HSV_H_MAX', IntToStr(HMax));
    Page.AddMetric('HSV_H_LEVELS', IntToStr(Lev));

    ClearPatch(Patch);
    BlitColor(Patch, Src, 8, 12, 160, 120);
    { 28 px bands with 22 px gutters: the caption is 12 px tall, so a 16 px
      gutter still let it land on the band below. }
    BlitPlane(Patch, Hp, 178, 12, 150, 28);
    BlitPlane(Patch, Sp, 178, 62, 150, 28);
    BlitPlane(Patch, Vp, 178, 112, 150, 28);
    Patch.DrawText('RGB built from HSV', 8, 140, 9, CvMuted);
    Patch.DrawText('H, scaled x255/' + IntToStr(G664HRange), 178, 44, 9, CvDim);
    Patch.DrawText('S, 255 or 0 by band', 178, 94, 9, CvDim);
    Patch.DrawText('V, 200 then 40..' + IntToStr(G664VTop), 178, 144, 9, CvDim);
    Patch.DrawText('H tops out at ' + IntToStr(HMax) + ' over ' + IntToStr(Lev) +
      ' levels', 8, 156, 9, CvAccentCyan);
    Page.AddCard('One colour, three planes',
      'RasterToHSV puts H in R, S in G and V in B, with H below HRange (180 by ' +
      'default) while S and V use the full byte. The hue plane is therefore ' +
      'darker than it looks: a sweep of 320 columns covers 180 levels, so each ' +
      'step is 1.78 degrees and nothing ever reads 255.',
      'H max ' + IntToStr(HMax), Patch, CvAccentCyan);
  finally
    Vp.Free; Sp.Free; Hp.Free;
  end;
  Page.AddCardParam(Page.CardCount - 1, 'HRANGE', IntToStr(G664HRange));
end;

{ ---- card 2: HSV to RGB and back ---------------------------------------- }

procedure BuildRoundTripCard(const Page: TCVPage; const Hsv, Src: TMRaster;
  const Patch: TMRaster);
var
  Back, Again: TMRaster;
  X, Y, DH, DS, DV, DR, EH, ES, EV, ER, N, Z0, Z1, Z2, Z3, Off, I: Integer;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
begin
  EH := 0; ES := 0; EV := 0; ER := 0;
  Z0 := 0; Z1 := 0; Z2 := 0; Z3 := 0; Off := 0;
  N := BW * BH;
  Back := RasterToHSV(Src, 180);
  try
    Again := HSVToRaster(Back, 180);
    try
      for Y := 0 to BH - 1 do
        for X := 0 to BW - 1 do
          begin
            DH := HueErr(Chan(Back.Pixel[X, Y], 0), Chan(Hsv.Pixel[X, Y], 0), 180);
            DS := Abs(Chan(Back.Pixel[X, Y], 1) - Chan(Hsv.Pixel[X, Y], 1));
            DV := Abs(Chan(Back.Pixel[X, Y], 2) - Chan(Hsv.Pixel[X, Y], 2));
            if DH > EH then EH := DH;
            if DS > ES then ES := DS;
            if DV > EV then EV := DV;
            if DH = 0 then Inc(Z0)
            else if DH = 1 then Inc(Z1)
            else if DH = 2 then Inc(Z2)
            else Inc(Z3);
            DR := 0;
            for I := 0 to 2 do
                DR := Max(DR, Abs(Chan(Again.Pixel[X, Y], I) -
                  Chan(Src.Pixel[X, Y], I)));
            if DR > ER then ER := DR;
            if DR > 0 then Inc(Off);
          end;
    finally
      Again.Free;
    end;
  finally
    Back.Free;
  end;

  Page.AddMetric('RT_H_MAX', IntToStr(EH));
  Page.AddMetric('RT_S_MAX', IntToStr(ES));
  Page.AddMetric('RT_V_MAX', IntToStr(EV));
  Page.AddMetric('RT_RGB_MAX', IntToStr(ER));
  Page.AddMetric('RT_RGB_OFF_PCT', CvFmtFloat(Off * 100 / N, 2));

  Vals[0] := Z0 * 100 / N; Vals[1] := Z1 * 100 / N;
  Vals[2] := Z2 * 100 / N; Vals[3] := Z3 * 100 / N;
  Names[0] := '0'; Names[1] := '1'; Names[2] := '2'; Names[3] := '3+';
  for I := 0 to 3 do Cols[I] := CvAccentBlue;
  Cols[0] := CvAccentGreen;

  ClearPatch(Patch);
  { Base 74 lifts the value row to 93; the three lines at 118 / 136 / 154 are
    clear of it, where the old base put the value row at 103 and the first line
    at 118. }
  BarPlot(Patch, Vals, Names, Cols, 74, 60, 34, 72, 40, 2);
  Patch.DrawText('hue error after RGB and back, percent of pixels', 6, 118, 9,
    CvDim);
  Patch.DrawText('S off by at most ' + IntToStr(ES) + ', V by ' + IntToStr(EV),
    6, 136, 9, CvMuted);
  Patch.DrawText('RGB comes back within ' + IntToStr(ER) + ' level(s)',
    6, 154, 9, CvAccentGreen);
  Page.AddCard('The trip is exact in hue, one step in light',
    'HSV to RGB to HSV returns the same hue on almost every pixel, because the ' +
    'hue sector survives the truncation in the RGB step. Saturation and value ' +
    'can move by a level when the float intermediate lands on a boundary, and ' +
    'the RGB that the second conversion produces is never more than one level ' +
    'away from where it started: the loss is quantisation, not the formula.',
    'hue err ' + IntToStr(EH), Patch, CvAccentGreen);
end;

{ ---- card 3: the range is a parameter, not a constant ------------------- }

procedure BuildRangeCard(const Page: TCVPage; const Src: TMRaster;
  const Patch: TMRaster);
var
  A, B, C, Sweep, R256: TMRaster;
  X, Y, I, L180, L256, H180, H256, Last, Wrong, ER, D: Integer;
  Vals: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
begin
  A := RasterToHSV(Src, 180);
  { The 256 range needs its own sweep: the board above only ever held 180
    distinct hues, so counting levels on it could never exceed 180. }
  Sweep := BuildHSV(256, G664VTop);
  R256 := HSVToRaster(Sweep, 256);
  B := RasterToHSV(R256, 256);
  try
    L180 := 0; L256 := 0; H180 := 0; H256 := 0;
    Last := -1;
    for X := 0 to BW - 1 do
      begin
        I := Chan(A.Pixel[X, 0], 0);
        if I > H180 then H180 := I;
        if I <> Last then begin Inc(L180); Last := I; end;
      end;
    Last := -1;
    for X := 0 to BW - 1 do
      begin
        I := Chan(B.Pixel[X, 0], 0);
        if I > H256 then H256 := I;
        if I <> Last then begin Inc(L256); Last := I; end;
      end;

    { The bytes carry no unit: reading a 180 raster as 256 is a silent scale. }
    Wrong := 0;
    C := HSVToRaster(A, 256);
    try
      for Y := 0 to BH - 1 do
        for X := 0 to BW - 1 do
          begin
            ER := 0;
            for I := 0 to 2 do
              begin
                D := Abs(Chan(C.Pixel[X, Y], I) - Chan(Src.Pixel[X, Y], I));
                if D > ER then ER := D;
              end;
            if ER > 4 then Inc(Wrong);
          end;
    finally
      C.Free;
    end;
    Page.AddMetric('RANGE_H180_MAX', IntToStr(H180));
    Page.AddMetric('RANGE_H180_LEVELS', IntToStr(L180));
    Page.AddMetric('RANGE_H256_MAX', IntToStr(H256));
    Page.AddMetric('RANGE_H256_LEVELS', IntToStr(L256));
    Page.AddMetric('RANGE_MIX_OFF_PCT', CvFmtFloat(Wrong * 100 / (BW * BH), 1));

    Vals[0] := L180; Vals[1] := L256;
    Names[0] := '180'; Names[1] := '256';
    Cols[0] := CvAccentCyan; Cols[1] := CvAccentViolet;

    ClearPatch(Patch);
    { Base 74 -> value row 93, lines 118 / 136 / 154. }
    BarPlot(Patch, Vals, Names, Cols, 74, 62, 90, 110, 56, 0);
    Patch.DrawText('distinct hue levels on the sweep', 6, 118, 9, CvDim);
    Patch.DrawText('tops out at ' + IntToStr(H180) + ' and ' + IntToStr(H256),
      6, 136, 9, CvMuted);
    Patch.DrawText('reading the 180 bytes as 256 wrecks ' +
      CvFmtFloat(Wrong * 100 / (BW * BH), 0) + '%', 6, 154, 9, CvAccentRose);
    Page.AddCard('Hue has no unit until you name the range',
      'HRange is 180 or 256 and nothing else; other values are refused. The ' +
      'same RGB produces 180 or 256 distinct hue steps depending on the ' +
      'parameter, and the stored bytes look identical either way, so a caller ' +
      'that converts with one range and reads back with the other rotates every ' +
      'hue by 256/180. Only the colour at hue zero survives.',
      'mix ' + CvFmtFloat(Wrong * 100 / (BW * BH), 0) + '%', Patch, CvAccentRose);
  finally
    B.Free; R256.Free; Sweep.Free; A.Free;
  end;
end;

{ ---- card 4: HLS is not HSV with a different letter --------------------- }

procedure BuildHLSCard(const Page: TCVPage; const Src: TMRaster;
  const Patch: TMRaster);
var
  HsvMap, HlsMap, Back: TMRaster;
  X, Y, I, L, V, D, D1, D2, D3, C1, C2, C3, MaxD, ER: Integer;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
begin
  HsvMap := RasterToHSV(Src, 180);
  HlsMap := RasterToHLS(Src, 180);
  try
    D1 := 0; D2 := 0; D3 := 0; C1 := 0; C2 := 0; C3 := 0; MaxD := 0;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          V := Chan(HsvMap.Pixel[X, Y], 2);
          L := Chan(HlsMap.Pixel[X, Y], 1);
          D := Abs(V - L);
          if D > MaxD then MaxD := D;
          if Y < 80 then begin D1 := D1 + D; Inc(C1); end
          else if Y < 160 then begin D2 := D2 + D; Inc(C2); end
          else begin D3 := D3 + D; Inc(C3); end;
        end;

    Back := HLSToRaster(HlsMap, 180);
    try
      ER := 0;
      for Y := 0 to BH - 1 do
        for X := 0 to BW - 1 do
          for I := 0 to 2 do
              ER := Max(ER, Abs(Chan(Back.Pixel[X, Y], I) -
                Chan(Src.Pixel[X, Y], I)));
    finally
      Back.Free;
    end;
    Page.AddMetric('HLS_VL_1', CvFmtFloat(D1 / C1, 2));
    Page.AddMetric('HLS_VL_2', CvFmtFloat(D2 / C2, 2));
    Page.AddMetric('HLS_VL_3', CvFmtFloat(D3 / C3, 2));
    Page.AddMetric('HLS_VL_MAX', IntToStr(MaxD));
    Page.AddMetric('HLS_RT_MAX', IntToStr(ER));

    Vals[0] := D1 / C1; Vals[1] := D2 / C2; Vals[2] := D3 / C3;
    Names[0] := 'sweep'; Names[1] := 'value'; Names[2] := 'grey';
    Cols[0] := CvAccentBlue; Cols[1] := CvAccentViolet; Cols[2] := CvAccentRose;

    ClearPatch(Patch);
    { Base 74 -> value row 93, lines 118 / 136 / 154. }
    BarPlot(Patch, Vals, Names, Cols, 74, 60, 60, 76, 44, 1);
    Patch.DrawText('mean gap between V and L, same pixels', 6, 118, 9, CvDim);
    Patch.DrawText('V is max(r,g,b), L is (max+min)/2, worst gap ' +
      IntToStr(MaxD), 6, 136, 9, CvMuted);
    Patch.DrawText('HLS round trip stays within ' + IntToStr(ER) + ' level(s)',
      6, 154, 9, CvAccentViolet);
    Page.AddCard('L is not V: half the gap is the darker channel',
      'HLS and HSV share H but disagree on the light axis: V is the largest ' +
      'channel, L is the midpoint of the range, so the two read the same colour ' +
      'far apart at full saturation and agree exactly when the colour is grey. ' +
      'HLS goes through a Single intermediate and rounds to even, so its round ' +
      'trip is a level or two looser than HSV.',
      'V-L ' + CvFmtFloat(D1 / C1, 0) + ' avg', Patch, CvAccentViolet);
  finally
    HlsMap.Free; HsvMap.Free;
  end;
end;

{ ---- card 5: grey has no hue ------------------------------------------- }

procedure BuildGreyCard(const Page: TCVPage; const Hsv, Src: TMRaster;
  const Patch: TMRaster);
var
  Back: TMRaster;
  X, Y, N, HMax, SMax, ER, Zero, One: Integer;
  Vals: array[0..1] of Double;
  Names: array[0..1] of string;
  Cols: array[0..1] of TRColor;
begin
  { The bottom band was built with S = 0; check what the library makes of it. }
  Back := RasterToHSV(Src, 180);
  try
    N := 0; HMax := 0; SMax := 0; ER := 0; Zero := 0; One := 0;
    for Y := 160 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          Inc(N);
          if Chan(Back.Pixel[X, Y], 0) > HMax then
              HMax := Chan(Back.Pixel[X, Y], 0);
          if Chan(Back.Pixel[X, Y], 1) > SMax then
              SMax := Chan(Back.Pixel[X, Y], 1);
          if (Chan(Back.Pixel[X, Y], 1) = Chan(Hsv.Pixel[X, Y], 1)) and
             (Chan(Back.Pixel[X, Y], 2) = Chan(Hsv.Pixel[X, Y], 2)) then
              Inc(Zero)
          else
              Inc(One);
          ER := Max(ER, Abs(Chan(Back.Pixel[X, Y], 2) - Chan(Hsv.Pixel[X, Y], 2)));
        end;
    Page.AddMetric('GREY_PIXELS', IntToStr(N));
    Page.AddMetric('GREY_H_MAX', IntToStr(HMax));
    Page.AddMetric('GREY_S_MAX', IntToStr(SMax));
    Page.AddMetric('GREY_EXACT_PCT', CvFmtFloat(Zero * 100 / N, 1));
    Page.AddMetric('GREY_V_ERR', IntToStr(ER));

    Vals[0] := Zero * 100 / N; Vals[1] := One * 100 / N;
    Names[0] := 'exact'; Names[1] := 'off';
    Cols[0] := CvAccentGreen; Cols[1] := CvAccentRose;

    ClearPatch(Patch);
    BlitColor(Patch, Src, 8, 12, 320, 50);
    Patch.DrawText('bottom band: S = 0 by construction', 8, 72, 9, CvMuted);
    { The bars sit in the right half so they cannot run through the two note
      lines, and the base was pulled up: at 150 the value row fell off the
      patch and the green bar covered the word survives. }
    BarPlot(Patch, Vals, Names, Cols, 132, 22, 250, 44, 34, 1);
    Patch.DrawText('hue reads ' + IntToStr(HMax) + ', saturation ' +
      IntToStr(SMax) + ' on ' + IntToStr(N) + ' grey pixels', 8, 88, 9, CvDim);
    Patch.DrawText('value keeps the level: ramp is exact',
      8, 106, 9, CvAccentGreen);
    Page.AddCard('Grey keeps no hue, so nothing can drift',
      'At zero saturation every channel is equal and the hue sector is ' +
      'arbitrary; the library writes 0 rather than inventing a colour, and the ' +
      'reverse conversion ignores h when s is 0. The grey band therefore ' +
      'survives the trip exactly while the saturated bands can move by one ' +
      'level. Hue is only meaningful where there is a difference to measure.',
      'exact ' + CvFmtFloat(Zero * 100 / N, 1) + '%', Patch, CvAccentGreen);
  finally
    Back.Free;
  end;
  Page.AddCardParam(Page.CardCount - 1, 'VTOP', IntToStr(G664VTop));
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TMRaster;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  I, J: Integer;
  T, U: TMRaster;
begin
  Perf.Start;
  for J := 1 to 10 do
    begin
      T := RasterToHSV(Src, 180);
      T.Free;
    end;
  Perf.Stop('c1', 'rgb2hsv');
  Ms[0] := Perf.ByName('c1').Milliseconds / 10;

  T := RasterToHSV(Src, 180);
  try
    Perf.Start;
    for J := 1 to 10 do
      begin
        U := HSVToRaster(T, 180);
        U.Free;
      end;
    Perf.Stop('c2', 'hsv2rgb');
    Ms[1] := Perf.ByName('c2').Milliseconds / 10;
  finally
    T.Free;
  end;

  Perf.Start;
  for J := 1 to 10 do
    begin
      T := RasterToHLS(Src, 180);
      T.Free;
    end;
  Perf.Stop('c3', 'rgb2hls');
  Ms[2] := Perf.ByName('c3').Milliseconds / 10;

  T := RasterToHLS(Src, 180);
  try
    Perf.Start;
    for J := 1 to 10 do
      begin
        U := HLSToRaster(T, 180);
        U.Free;
      end;
    Perf.Stop('c4', 'hls2rgb');
    Ms[3] := Perf.ByName('c4').Milliseconds / 10;
  finally
    T.Free;
  end;

  for I := 0 to 3 do
      Page.AddMetric('COST_C' + IntToStr(I) + '_MS', CvFmtFloat(Ms[I], 2));
  Names[0] := 'HSV in'; Names[1] := 'HSV out';
  Names[2] := 'HLS in'; Names[3] := 'HLS out';
  for I := 0 to 3 do Cols[I] := CvAccentCyan;
  Cols[1] := CvAccentBlue; Cols[3] := CvAccentViolet;

  ClearPatch(Patch);
  { Base 74 -> value row 93, lines 118 / 136 / 154. }
  BarPlot(Patch, Ms, Names, Cols, 74, 58, 8, 80, 56, 2);
  Patch.DrawText('ms per call on 320 by 240, alpha copied through', 6, 118,
    9, CvDim);
  { "in integers" lost its tail off the plate edge. }
  Patch.DrawText('HLS pays a Single per pixel, HSV is integer',
    6, 136, 9, CvMuted);
  Patch.DrawText('the four are within a factor of ' +
    CvFmtFloat(Max(Max(Ms[0], Ms[1]), Max(Ms[2], Ms[3])) /
    Max(0.01, Min(Min(Ms[0], Ms[1]), Min(Ms[2], Ms[3]))), 1), 6, 154, 9,
    CvAccentLime);
  Page.AddCard('Both conversions are one pass, HLS carries a float',
    'Every call walks the raster once and writes a new one, so the cost is a ' +
    'per-pixel branch plus a division in the HSV path and a Single round trip ' +
    'in the HLS path. Nothing here is a bottleneck next to a filter, but the ' +
    'ratio shows why the integer path is the one used inside tight loops.',
    CvFmtFloat(Ms[0], 1) + ' ms', Patch, CvAccentLime);
end;

procedure TCV664Page.Build;
var
  Hsv, Src: TMRaster;
  Patch: TMRaster;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil; Hsv := nil; Src := nil;
  Perf := TCvPerfLog.Create;
  try
    Hsv := BuildHSV(G664HRange, G664VTop);
    Src := HSVToRaster(Hsv, G664HRange);

    NewPatch; BuildTripleCard(Self, Hsv, Src, Patch);
    NewPatch; BuildRoundTripCard(Self, Hsv, Src, Patch);
    NewPatch; BuildRangeCard(Self, Src, Patch);
    NewPatch; BuildHLSCard(Self, Src, Patch);
    NewPatch; BuildGreyCard(Self, Hsv, Src, Patch);
    NewPatch; BuildCostCard(Self, Src, Patch, Perf);

    AddNote('The board is built in HSV and converted once, so the RGB used by ' +
      'every card is the library output rather than a hand written formula.');
    AddNote('HRange accepts 180 or 256 only; the bytes carry no unit of their own.');
    AddNote('HLS reports H in R, L in G and S in B, matching the upstream layout.');
  finally
    Perf.Free;
    if Src <> nil then Src.Free;
    if Hsv <> nil then Hsv.Free;
  end;
end;

constructor TCV664Page.Create;
begin
  inherited Create('_664_CvTool_ColorSpaces', 'Colour spaces: HSV, HLS, back',
    'Same colour spelled three ways, and what the round trip keeps.');
  G664HRange := 180;
  G664VTop := 255;
end;

function CreatePage: TCVPage;
begin
  Result := TCV664Page.Create;
end;

end.
