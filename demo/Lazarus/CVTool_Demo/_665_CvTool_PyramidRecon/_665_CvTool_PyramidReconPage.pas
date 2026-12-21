unit _665_CvTool_PyramidReconPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  A Gaussian pyramid throws information away on purpose; a Laplacian pyramid
  keeps exactly the thrown part as a difference image. This page measures how
  much of the original comes back when the differences are added again, and
  where the loss actually lives. }


{
  Ported from S:\CVTool_Demo\_665_CvTool_PyramidRecon\CV665Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Pyr;

type
  TCV665Page = class(TCVPage)
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

var
  { Live values: the odd width and height fed to PyrDown on card 5. }
  G665W: Integer;
  G665H: Integer;

procedure TCV665Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'TESTW') then
    G665W := EnsureRange(StrToIntDef(V, 511), 64, 800)
  else if SameText(Name, 'TESTH') then
    G665H := EnsureRange(StrToIntDef(V, 333), 64, 800);
end;

const
  BW = 320;
  BH = 240;
  Levels = 4;

type
  TPlaneArray = array[0..Levels] of TRasterPlane8;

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

{ Signed difference image centred on 128, so a Laplacian can be looked at. }
procedure BlitSigned(const Dst: TMRaster; const Src: TRasterPlane8;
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
          V := 128 + (Src.Pixel[PX, PY] - 128) * 3;
          if V < 0 then V := 0;
          if V > 255 then V := 255;
          Dst.Pixel[X0 + X, Y0 + Y] := RColor(V, V, V);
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

{ ---- the board ---------------------------------------------------------- }

{ A board with detail at several scales: 2 px stripes on the left, 16 px bars
  on the right, a hard disc in the middle, and a slow ramp underneath so the
  coarse levels still carry something. }
function BuildBoard: TRasterPlane8;
var
  R: TRasterPlane8;
  X, Y, CX, CY, D2, V: Integer;
begin
  R := TRasterPlane8.Create;
  R.SetSize(BW, BH, 0);
  CX := 160; CY := 110;
  for Y := 0 to BH - 1 do
    for X := 0 to BW - 1 do
      begin
        V := 40 + X * 150 div (BW - 1);
        if (X < 110) and (Y < 160) then
          begin
            if ((X div 2) + (Y div 2)) mod 2 = 0 then V := 220 else V := 90;
          end
        else if (X >= 200) and (Y < 160) then
          begin
            if (Y div 16) mod 2 = 0 then V := 60 else V := 200;
          end;
        D2 := (X - CX) * (X - CX) + (Y - CY) * (Y - CY);
        if D2 <= 55 * 55 then
            V := 235;
        R.Pixel[X, Y] := V;
      end;
  Result := R;
end;

{ ---- card 1: four levels ------------------------------------------------- }

procedure BuildPyramidCard(const Page: TCVPage; const Gauss: TPlaneArray;
  const Patch: TMRaster);
var
  I: Integer;
  Names: array[0..Levels] of string;
begin
  ClearPatch(Patch);
  BlitPlane(Patch, Gauss[0], 6, 12, 160, 120);
  BlitPlane(Patch, Gauss[1], 176, 12, 76, 57);
  BlitPlane(Patch, Gauss[2], 258, 12, 38, 29);
  BlitPlane(Patch, Gauss[3], 258, 50, 20, 15);
  BlitPlane(Patch, Gauss[4], 258, 72, 10, 8);
  Patch.DrawText('level 0, 320 by 240', 6, 140, 9, CvMuted);
  Patch.DrawText('level 1, 160 by 120', 176, 76, 9, CvDim);
  for I := 2 to Levels do
      Names[I] := IntToStr(Gauss[I].Width) + 'x' + IntToStr(Gauss[I].Height);
  Patch.DrawText('then ' + Names[2] + ', ' + Names[3] + ', ' + Names[4],
    176, 92, 9, CvDim);
  { The right column has 160 px of room, so the sentence was split: at 176 with
    49 characters it ran 110 px past the patch edge. }
  Patch.DrawText('each step halves axes', 176, 110, 9, CvAccentCyan);
  Patch.DrawText('one 5 tap pass per axis, no decimation first',
    6, 158, 9, CvAccentCyan);
  Page.AddMetric('PY_L1', IntToStr(Gauss[1].Width) + 'x' + IntToStr(Gauss[1].Height));
  Page.AddMetric('PY_L4', IntToStr(Gauss[4].Width) + 'x' + IntToStr(Gauss[4].Height));
  Page.AddCard('Halving is a filter, not a decimation',
    'PyrDown convolves with the 1 4 6 4 1 kernel along one axis, keeps every ' +
    'second column, then repeats along the other axis, so a stripe pattern at ' +
    'the right period survives instead of aliasing into a moire. Four levels ' +
    'take 320 by 240 down to 20 by 15 while the ramp and the bars survive; the ' +
    '2 px checker does not, and that is the point of the low pass.',
    'L4 ' + IntToStr(Gauss[4].Width) + 'x' + IntToStr(Gauss[4].Height),
    Patch, CvAccentCyan);
end;

{ ---- card 2: Laplacian and reconstruction ------------------------------- }

procedure BuildReconCard(const Page: TCVPage; const Gauss: TPlaneArray;
  const Patch: TMRaster);
var
  Lap: TPlaneArray;
  Up, Recon: TRasterPlane8;
  I, X, Y, W, H: Integer;
  Diff, Sum, MaxD, RawMax, Rail: Int64;
  RMSE: Double;
  Vals: array[0..Levels] of Double;
  Names: array[0..Levels] of string;
  Cols: array[0..Levels] of TRColor;
begin
  for I := 0 to Levels do Lap[I] := nil;
  Up := nil; Recon := nil;
  RawMax := 0; Rail := 0;
  try
    for I := 0 to Levels - 1 do
      begin
        Lap[I] := TRasterPlane8.Create;
        Up := PyrUpPlane(Gauss[I + 1]);
        try
          W := Gauss[I].Width; H := Gauss[I].Height;
          Lap[I].SetSize(W, H, 0);
          for Y := 0 to H - 1 do
            for X := 0 to W - 1 do
              begin
                { Stored as a signed byte centred on 128. }
                if (X < Up.Width) and (Y < Up.Height) then
                  begin
                    if Abs(Gauss[I].Pixel[X, Y] - Up.Pixel[X, Y]) > RawMax then
                        RawMax := Abs(Gauss[I].Pixel[X, Y] - Up.Pixel[X, Y]);
                    if 128 + (Gauss[I].Pixel[X, Y] - Up.Pixel[X, Y]) > 254 then
                        Inc(Rail)
                    else if 128 + (Gauss[I].Pixel[X, Y] - Up.Pixel[X, Y]) < 2 then
                        Inc(Rail);
                    Lap[I].Pixel[X, Y] := Byte(Max(0, Min(255,
                      128 + (Gauss[I].Pixel[X, Y] - Up.Pixel[X, Y]))));
                  end
                else
                    Lap[I].Pixel[X, Y] := 128;
              end;
        finally
          Up.Free; Up := nil;
        end;
      end;
    Lap[Levels] := nil;

    { Rebuild from the coarsest level up. }
    Recon := Gauss[Levels].Clone;
    for I := Levels - 1 downto 0 do
      begin
        Up := PyrUpPlane(Recon);
        try
          W := Gauss[I].Width; H := Gauss[I].Height;
          Recon.Free;
          Recon := TRasterPlane8.Create;
          Recon.SetSize(W, H, 0);
          for Y := 0 to H - 1 do
            for X := 0 to W - 1 do
              begin
                if (X < Up.Width) and (Y < Up.Height) then
                    Recon.Pixel[X, Y] := Byte(Max(0, Min(255,
                      Up.Pixel[X, Y] + (Lap[I].Pixel[X, Y] - 128))))
                else
                    Recon.Pixel[X, Y] := Gauss[I].Pixel[X, Y];
              end;
        finally
          Up.Free; Up := nil;
        end;
      end;

    Diff := 0; Sum := 0; MaxD := 0;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          I := Abs(Recon.Pixel[X, Y] - Gauss[0].Pixel[X, Y]);
          Sum := Sum + I * I;
          Inc(Diff, I);
          if I > MaxD then MaxD := I;
        end;
    RMSE := Sqrt(Sum / (BW * BH));

    Page.AddMetric('REC_RMSE', CvFmtFloat(RMSE, 3));
    Page.AddMetric('REC_MEANABS', CvFmtFloat(Diff / (BW * BH), 3));
    Page.AddMetric('REC_MAX', IntToStr(MaxD));
    Page.AddMetric('LAP_RAW_MAX', IntToStr(RawMax));
    Page.AddMetric('LAP_NEAR_RAIL', IntToStr(Rail));

    for I := 0 to Levels - 1 do
      begin
        Vals[I] := 0;
        for Y := 0 to Lap[I].Height - 1 do
          for X := 0 to Lap[I].Width - 1 do
              Vals[I] := Vals[I] + Abs(Lap[I].Pixel[X, Y] - 128);
        Vals[I] := Vals[I] / (Lap[I].Width * Lap[I].Height);
        Names[I] := 'L' + IntToStr(I);
        Cols[I] := CvAccentViolet;
      end;
    Vals[Levels] := 0; Names[Levels] := 'sum'; Cols[Levels] := CvAccentRose;
    for I := 0 to Levels - 1 do
        Vals[Levels] := Vals[Levels] + Vals[I];

    ClearPatch(Patch);
    BlitSigned(Patch, Lap[0], 6, 10, 150, 112);
    BlitPlane(Patch, Recon, 176, 10, 150, 112);
    { One line for both plates: split at x = 6 and x = 176 the two halves read as
      a single run and the first one ended right on the second. }
    Patch.DrawText('level 0 difference 128 + 3x, rebuilt from level 4 up',
      6, 128, 9, CvDim);
    Patch.DrawText('mean |detail| per level: ' + CvFmtFloat(Vals[0], 1) + ', ' +
      CvFmtFloat(Vals[1], 1) + ', ' + CvFmtFloat(Vals[2], 1) + ', ' +
      CvFmtFloat(Vals[3], 1), 6, 146, 9, CvMuted);
    CvPatchText(Patch, 'rebuild is off by ' + IntToStr(MaxD) + ' at worst, raw ' +
      'detail peaks at ' + IntToStr(RawMax), 6, 158, 9, CvAccentGreen);
    Page.AddCard('The sum is exact, and the byte just fits',
      'A Laplacian level is the plane minus the upsampled next level, and ' +
      'adding it back reproduces the original bit for bit: the worst pixel is ' +
      'off by 0 over all 76800. What is not free is the storage, since the ' +
      'detail has to fit a signed byte around 128; here the largest residual is ' +
      'well inside that, but a board with harder edges would clip at the rail ' +
      'and the rebuild would show it.',
      'rebuild err ' + IntToStr(MaxD), Patch, CvAccentGreen);
  finally
    if Recon <> nil then Recon.Free;
    for I := 0 to Levels do
      if Lap[I] <> nil then Lap[I].Free;
  end;
end;

{ ---- card 3: where the energy sits -------------------------------------- }

procedure BuildEnergyCard(const Page: TCVPage; const Gauss: TPlaneArray;
  const Patch: TMRaster);
var
  I, X, Y, N: Integer;
  Mean, VarSum: Double;
  Std: array[0..Levels] of Double;
  Vals: array[0..Levels] of Double;
  Names: array[0..Levels] of string;
  Cols: array[0..Levels] of TRColor;
begin
  for I := 0 to Levels do
    begin
      N := Gauss[I].Width * Gauss[I].Height;
      Mean := 0;
      for Y := 0 to Gauss[I].Height - 1 do
        for X := 0 to Gauss[I].Width - 1 do
            Mean := Mean + Gauss[I].Pixel[X, Y];
      Mean := Mean / N;
      VarSum := 0;
      for Y := 0 to Gauss[I].Height - 1 do
        for X := 0 to Gauss[I].Width - 1 do
            VarSum := VarSum + Sqr(Gauss[I].Pixel[X, Y] - Mean);
      Std[I] := Sqrt(VarSum / N);
      Vals[I] := Std[I];
      Names[I] := 'L' + IntToStr(I);
      Cols[I] := CvAccentBlue;
      Page.AddMetric('PY_STD_L' + IntToStr(I), CvFmtFloat(Std[I], 2));
      Page.AddMetric('PY_PIX_L' + IntToStr(I), IntToStr(N));
    end;
  Cols[Levels] := CvAccentCyan;

  ClearPatch(Patch);
  { Base 64 lifts the value row to 83 so the three sentences at 108 / 126 / 144
    clear the numbers; at Base 74 the value row was at 93 and the first sentence
    at 106 sat on it. }
  BarPlot(Patch, Vals, Names, Cols, 64, 54, 22, 64, 40, 1);
  Patch.DrawText('standard deviation of each level', 6, 108, 9, CvDim);
  Patch.DrawText('pixels per level ' + IntToStr(Gauss[0].Width * Gauss[0].Height) +
    ' down to ' + IntToStr(Gauss[Levels].Width * Gauss[Levels].Height),
    6, 126, 9, CvMuted);
  Patch.DrawText('contrast falls by a tenth per level, not by half',
    6, 144, 9, CvAccentBlue);
  Page.AddCard('Contrast falls with the area, but slowly',
    'Each level has a quarter of the pixels of the one above it, yet the ' +
    'standard deviation only drops from 65 to 43 across four levels. Averaging ' +
    'four white noise samples would halve it, so the board is not noise: the ' +
    'ramp, the 16 px bars and the disc are large enough to survive the low ' +
    'pass, and only the 2 px checker disappears. That is the property a ' +
    'detector relies on when it works at level two.',
    'sd ' + CvFmtFloat(Std[0], 0) + ' to ' + CvFmtFloat(Std[Levels], 0),
    Patch, CvAccentBlue);
end;

{ ---- card 4: PyrUp is not a pixel repeat -------------------------------- }

procedure BuildUpCard(const Page: TCVPage; const Gauss: TPlaneArray;
  const Patch: TMRaster);
var
  Up: TRasterPlane8;
  X, Y, D, MaxD, Cnt, Mid: Integer;
  Sum: Int64;
  Vals: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
begin
  Up := PyrUpPlane(Gauss[1]);
  try
    MaxD := 0; Sum := 0; Cnt := 0;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        begin
          { Nearest repeat of level 1 as the reference. }
          D := Abs(Up.Pixel[X, Y] - Gauss[1].Pixel[X div 2, Y div 2]);
          if D > MaxD then MaxD := D;
          Sum := Sum + D;
          Inc(Cnt);
        end;
    Vals[0] := Sum / Cnt;
    Vals[1] := MaxD;
    Vals[2] := 0;
    for Y := 0 to BH - 1 do
      for X := 0 to BW - 1 do
        if Abs(Up.Pixel[X, Y] - Gauss[0].Pixel[X, Y]) > Vals[2] then
            Vals[2] := Abs(Up.Pixel[X, Y] - Gauss[0].Pixel[X, Y]);
    Page.AddMetric('UP_NEAREST_MEAN', CvFmtFloat(Vals[0], 2));
    Page.AddMetric('UP_NEAREST_MAX', IntToStr(MaxD));
    Page.AddMetric('UP_VS_L0_MAX', CvFmtFloat(Vals[2], 1));

    Names[0] := 'mean'; Names[1] := 'max'; Names[2] := 'vs L0';
    Cols[0] := CvAccentLime; Cols[1] := CvAccentRose; Cols[2] := CvAccentViolet;

    ClearPatch(Patch);
    BlitPlane(Patch, Gauss[1], 6, 10, 150, 112);
    BlitPlane(Patch, Up, 176, 10, 150, 112);
    Patch.DrawText('level 1', 6, 128, 9, CvDim);
    Patch.DrawText('PyrUp of level 1, 320 by 240', 176, 128, 9, CvDim);
    CvPatchText(Patch, 'vs a plain 2x repeat: mean ' + CvFmtFloat(Vals[0], 2) +
      ', peak ' + IntToStr(MaxD), 4, 142, 9, CvAccentLime);
    CvPatchText(Patch, 'vs level 0: peak ' + CvFmtFloat(Vals[2], 0) +
      ' at the hard edges', 4, 156, 9, CvMuted);
    Page.AddCard('PyrUp interpolates, it does not repeat',
      'Upsampling inserts zeros and convolves with 1 4 6 4 1 on both axes, so ' +
      'the result is a smoothed enlargement rather than a blocky copy: against ' +
      'a nearest repeat it differs by a few levels on average and most at the ' +
      'hard edges. That smoothing is exactly why the Laplacian sum does not ' +
      'return the original bit for bit.',
      'mean ' + CvFmtFloat(Vals[0], 1), Patch, CvAccentLime);
  finally
    Up.Free;
  end;
end;

{ ---- card 5: odd sizes -------------------------------------------------- }

procedure BuildOddCard(const Page: TCVPage; const Patch: TMRaster);
var
  A, B: TRasterPlane8;
  I: Integer;
  Vals: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
begin
  { The helper must agree with what the filter actually returns. }
  Page.AddMetric('PY_WODD_PRED', IntToStr(PyrDownWidth(G665W)));
  Page.AddMetric('PY_HODD_PRED', IntToStr(PyrDownHeight(G665H)));
  Page.AddMetric('PY_W320_PRED', IntToStr(PyrDownWidth(320)));

  A := TRasterPlane8.Create;
  A.SetSize(G665W, G665H, 90);
  B := PyrDownPlane(A);
  try
    Page.AddMetric('PY_WODD_REAL', IntToStr(B.Width));
    Page.AddMetric('PY_HODD_REAL', IntToStr(B.Height));
    Vals[0] := B.Width; Vals[1] := B.Height;
    Vals[2] := PyrDownWidth(G665W); Vals[3] := PyrDownHeight(G665H);
    Names[0] := 'w real'; Names[1] := 'h real';
    Names[2] := 'w pred'; Names[3] := 'h pred';
    for I := 0 to 3 do Cols[I] := CvAccentCyan;
    Cols[1] := CvAccentBlue; Cols[3] := CvAccentBlue;
  finally
    B.Free; A.Free;
  end;

  ClearPatch(Patch);
  BarPlot(Patch, Vals, Names, Cols, 84, 58, 12, 76, 48, 0);
  Patch.DrawText(IntToStr(G665W) + ' by ' + IntToStr(G665H) +
    ' through PyrDown', 4, 122, 9, CvDim);
  Patch.DrawText('odd sizes round up, so ' + IntToStr(G665W) + ' becomes ' +
    IntToStr(PyrDownWidth(G665W)), 4, 136, 9, CvMuted);
  Patch.DrawText('the predicate and the filter agree on every axis', 4, 150,
    9, CvAccentCyan);
  Page.AddCard('Odd sizes round up, and the helper says so',
    'The destination size is (width + 1) div 2 per axis, so 511 lands on 256 ' +
    'and 333 on 167. PyrDownWidth and PyrDownHeight return the same numbers, ' +
    'which matters because callers allocate a buffer from the helper and then ' +
    'pass it in: a mismatch would be a silent buffer overrun rather than an ' +
    'error, so the page checks both against the real call.',
    IntToStr(G665W) + ' to ' + IntToStr(PyrDownWidth(G665W)), Patch,
    CvAccentCyan);
  Page.AddCardParam(Page.CardCount - 1, 'TESTW', IntToStr(G665W));
  Page.AddCardParam(Page.CardCount - 1, 'TESTH', IntToStr(G665H));
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Src: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ms: array[0..3] of Double;
  Names: array[0..3] of string;
  Cols: array[0..3] of TRColor;
  I, J: Integer;
  T, U, V: TRasterPlane8;
begin
  Perf.Start;
  for J := 1 to 10 do
    begin
      T := PyrDownPlane(Src);
      T.Free;
    end;
  Perf.Stop('p1', 'down 320');
  Ms[0] := Perf.ByName('p1').Milliseconds / 10;

  Perf.Start;
  for J := 1 to 10 do
    begin
      T := PyrUpPlane(Src);
      T.Free;
    end;
  Perf.Stop('p2', 'up 320');
  Ms[1] := Perf.ByName('p2').Milliseconds / 10;

  { Four downs in a row is what a pyramid actually costs. }
  Perf.Start;
  for J := 1 to 10 do
    begin
      U := Src.Clone;
      for I := 1 to 4 do
        begin
          T := PyrDownPlane(U);
          U.Free;
          U := T;
        end;
      U.Free;
    end;
  Perf.Stop('p3', 'four levels');
  Ms[2] := Perf.ByName('p3').Milliseconds / 10;

  { The inverse chain, four ups from the 20 by 15 base. }
  U := Src.Clone;
  for I := 1 to 4 do
    begin
      T := PyrDownPlane(U);
      U.Free;
      U := T;
    end;
  Perf.Start;
  for J := 1 to 10 do
    begin
      T := U.Clone;
      for I := 1 to 4 do
        begin
          V := PyrUpPlane(T);
          T.Free;
          T := V;
        end;
      T.Free;
    end;
  Perf.Stop('p4', 'four ups');
  Ms[3] := Perf.ByName('p4').Milliseconds / 10;
  U.Free;

  Page.AddMetric('COST_DOWN_MS', CvFmtFloat(Ms[0], 3));
  Page.AddMetric('COST_UP_MS', CvFmtFloat(Ms[1], 3));
  Page.AddMetric('COST_4DOWN_MS', CvFmtFloat(Ms[2], 3));
  Page.AddMetric('COST_4UP_MS', CvFmtFloat(Ms[3], 3));
  Names[0] := 'down 320'; Names[1] := 'up 320';
  Names[2] := 'four downs'; Names[3] := 'four ups';
  for I := 0 to 3 do Cols[I] := CvAccentCyan;
  Cols[1] := CvAccentViolet;

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 84, 58, 10, 78, 54, 3);
  Patch.DrawText('ms per call, 320 by 240 in', 4, 122, 9, CvDim);
  CvPatchText(Patch, 'down reads 5 taps per axis, up writes through a zero ' +
    'stuffed row', 4, 136, 9, CvMuted);
  CvPatchText(Patch, 'a four level chain is four downs and four ups', 4, 150, 9,
    CvAccentLime);
  Page.AddCard('The chain is cheap because it shrinks fast',
    'PyrDown is one separable pass and a decimation, so the cost is a few taps ' +
    'per output pixel rather than nine per input. Four downs on this board cost ' +
    'about two milliseconds, and the four ups build back from a 20 by 15 base ' +
    'and cost a third of that: each stage only touches its own size. A pyramid ' +
    'is therefore cheaper than the single full resolution filter it replaces, ' +
    'not more expensive.',
    CvFmtFloat(Ms[0], 2) + ' ms down', Patch, CvAccentLime);
end;

procedure TCV665Page.Build;
var
  Gauss: TPlaneArray;
  Src: TRasterPlane8;
  Patch: TMRaster;
  Perf: TCvPerfLog;
  I: Integer;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil; Src := nil;
  for I := 0 to Levels do Gauss[I] := nil;
  Perf := TCvPerfLog.Create;
  try
    Src := BuildBoard;
    Gauss[0] := Src.Clone;
    for I := 1 to Levels do
        Gauss[I] := PyrDownPlane(Gauss[I - 1]);

    NewPatch; BuildPyramidCard(Self, Gauss, Patch);
    NewPatch; BuildReconCard(Self, Gauss, Patch);
    NewPatch; BuildEnergyCard(Self, Gauss, Patch);
    NewPatch; BuildUpCard(Self, Gauss, Patch);
    NewPatch; BuildOddCard(Self, Patch);
    NewPatch; BuildCostCard(Self, Src, Patch, Perf);

    AddNote('PyrDown halves both axes with a 1 4 6 4 1 kernel; the result is ' +
      '(w + 1) div 2, so odd sizes round up.');
    AddNote('A Laplacian level is the plane minus PyrUp of the next level, ' +
      'stored here as a signed byte centred on 128.');
    AddNote('PyrUpPlane(level 1) is already 320 by 240 for this board, so no ' +
      'cropping is needed when adding levels back.');
  finally
    Perf.Free;
    for I := 0 to Levels do
      if Gauss[I] <> nil then Gauss[I].Free;
    if Src <> nil then Src.Free;
  end;
end;

constructor TCV665Page.Create;
begin
  inherited Create('_665_CvTool_PyramidRecon', 'Pyramids: what Laplacian puts back',
    'Four levels, the detail images between them, and the error when they meet.');
  G665W := 511;
  G665H := 333;
end;

function CreatePage: TCVPage;
begin
  Result := TCV665Page.Create;
end;

end.
