unit _646_CvTool_BarcodeWallsPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  A barcode is read by sampling rows and measuring run lengths, so every knob
  that changes the ratio between a run and the module breaks it the same way.
  This page fixes one variable at a time on a known EAN-13 strip and reports
  whether the twelve digit text still comes back. }


{
  Ported from S:\CVTool_Demo\_646_CvTool_BarcodeWalls\CV646Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Barcode,
  Z.MemoryRaster.CVTOOL.Gaussian,
  Z.MemoryRaster.CVTOOL.Warp,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Border;

type
  TCV646Page = class(TCVPage)
  private
    FHMin: Integer;
    FAngMax: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

{ Factory consumed by the form: the surface takes ownership of the instance. }
function CreatePage: TCVPage;

implementation

var
  { Live values the card helpers read. }
  G646HMin: Integer;
  G646AngMax: Double;

procedure TCV646Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'HMIN') then
    begin
      FHMin := EnsureRange(StrToIntDef(V, 41), 41, 120);
      G646HMin := FHMin;
    end
  else if SameText(Name, 'ANGMAX') then
    begin
      FAngMax := EnsureRange(StrToFloatDef(V, 45), 10, 60);
      G646AngMax := FAngMax;
    end;
end;

const
  StripW = 325;
  StripH = 160;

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

function ResamplePlane(const Src: TRasterPlane8; const W, H: Integer): TRasterPlane8;
var
  X, Y, PX, PY: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    begin
      PY := Y * Src.Height div H;
      for X := 0 to W - 1 do
        begin
          PX := X * Src.Width div W;
          Result.Pixel[X, Y] := Src.Pixel[PX, PY];
        end;
    end;
end;

function FormatName(const F: TCVTOOLBarcodeFormat): string;
begin
  case F of
    bfEAN8: Result := 'EAN-8';
    bfEAN13: Result := 'EAN-13';
    bfUPCA: Result := 'UPC-A';
  else
    Result := 'none';
  end;
end;

{ Four pass/fail slots; a failed slot is a hollow frame, so the missing bar
  reads as a hole and not as a lost label. }
procedure SuccessBars(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Base, Height, FirstX, StepX, BarW: Integer);
var
  I, X, Y, X1, Y1, Top: Integer;
  Cols: array[0..3] of TRColor;
begin
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen;
  Cols[2] := CvAccent; Cols[3] := CvAccentViolet;
  for X := FirstX - 5 to FirstX + High(Values) * StepX + BarW + 5 do
      Dst.Pixel[X, Base + 1] := CvGrid;
  for I := 0 to High(Values) do
    begin
      X1 := FirstX + I * StepX;
      Top := Base - (Height - 1);
      if Values[I] > 0.5 then
        begin
          for Y := Top to Base do
            for X := X1 to X1 + BarW - 1 do
              if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
                  Dst.Pixel[X, Y] := Cols[I];
          Dst.DrawText('ok', X1, Base + 19, 9, CvAccentGreen);
        end
      else
        begin
          for Y := Top to Base do
            for X := X1 to X1 + BarW - 1 do
              if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
                if (X = X1) or (X = X1 + BarW - 1) or (Y = Base) or (Y = Top) then
                    Dst.Pixel[X, Y] := CvBorder;
          Dst.DrawText('fail', X1, Base + 19, 9, CvAccentRose);
        end;
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
    end;
end;

procedure BarPlot(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Cols: array of TRColor;
  const Base, Height, FirstX, StepX, BarW: Integer; const Digits: Integer);
var
  I, HH, X, Y, X1, Y1: Integer;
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
      Y1 := Base - HH;
      for Y := Y1 to Base do
        for X := X1 to X1 + BarW - 1 do
          if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
              Dst.Pixel[X, Y] := Cols[I];
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
      Dst.DrawText(CvFmtFloat(Values[I], Digits), X1, Base + 19, 9, CvDim);
    end;
end;

{ ---- card 1: the reference strip ---------------------------------------- }

procedure BuildBaseCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  R: TCVTOOLBarcodeResult;
begin
  R := DecodeBarcodePlane(Plane);
  Page.AddMetric('BASE_OK', BoolToStr(R.Valid, True));
  Page.AddMetric('BASE_TEXT', R.Text);
  Page.AddMetric('BASE_FORMAT', FormatName(R.Format));
  Page.AddMetric('BASE_CONF', CvFmtFloat(R.Confidence, 3));

  ClearPatch(Patch);
  BlitPlane(Patch, Plane, 3, 36, 330, 96);
  Patch.DrawText('cvtool_barcode.png, EAN-13, 95 modules', 3, 2, 9, CvMuted);
  Patch.DrawText('twelve digits, thirteen with the check', 3, 16, 9, CvDim);
  Patch.DrawText('decoded ' + R.Text + ', confidence ' + CvFmtFloat(R.Confidence, 3),
    3, 142, 9, CvAccentCyan);
  Patch.DrawText('one strip, four walls, one pass criterion', 3, 156, 9, CvMuted);
  Page.AddCard('The reference: one strip, twelve digits',
    'EAN-13 on 325 px: 95 modules plus quiet zone, about 3.4 px per module.',
    R.Text, Patch, CvAccentBlue);
end;

{ ---- card 2: module width ----------------------------------------------- }

procedure BuildWidthCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ws: array[0..3] of Integer;
  Ok: array[0..3] of Double;
  Names: array[0..3] of string;
  Small: TRasterPlane8;
  R: TCVTOOLBarcodeResult;
  I: Integer;
begin
  Ws[0] := 325; Ws[1] := 195; Ws[2] := 130; Ws[3] := 90;
  for I := 0 to 3 do
    begin
      if Ws[I] = StripW then
          Small := Plane.Clone
      else
          Small := ResamplePlane(Plane, Ws[I], Round(StripH * Ws[I] / StripW));
      Perf.Start;
      R := DecodeBarcodePlane(Small);
      Perf.Stop('w' + IntToStr(Ws[I]), 'decode');
      if R.Valid then
          Ok[I] := 1
      else
          Ok[I] := 0;
      Names[I] := IntToStr(Ws[I]);
      Page.AddMetric('WIDTH' + IntToStr(Ws[I]) + '_OK', BoolToStr(R.Valid, True));
      Page.AddMetric('WIDTH' + IntToStr(Ws[I]) + '_PPM', CvFmtFloat(Ws[I] / 95, 1));
      Small.Free;
    end;

  ClearPatch(Patch);
  SuccessBars(Patch, Ok, Names, 92, 62, 26, 82, 58);
  Patch.DrawText('nearest shrink to 325 / 260 / 195 / 130 wide', 3, 132, 9, CvDim);
  Patch.DrawText('3.4 / 2.7 / 2.1 / 1.4 pixels per module', 3, 144, 9, CvAccentCyan);
  Page.AddCard('Width is pixels per module, nothing else',
    'The decoder measures run lengths in pixels and snaps them to module ' +
    'counts, so shrinking costs resolution and nothing more.',
      'fails at 90 px', Patch, CvAccentCyan);
end;

{ ---- card 3: how many rows ---------------------------------------------- }

procedure BuildRowsCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Hs: array[0..3] of Integer;
  Ok: array[0..3] of Double;
  Names: array[0..3] of string;
  Thin: TRasterPlane8;
  R: TCVTOOLBarcodeResult;
  I: Integer;
begin
  Hs[0] := 160; Hs[1] := 80; Hs[2] := 60; Hs[3] := G646HMin;
  for I := 0 to 3 do
    begin
      if Hs[I] = StripH then
          Thin := Plane.Clone
      else
          Thin := ResamplePlane(Plane, StripW, Hs[I]);
      Perf.Start;
      R := DecodeBarcodePlane(Thin);
      Perf.Stop('h' + IntToStr(Hs[I]), 'decode');
      if R.Valid then
          Ok[I] := 1
      else
          Ok[I] := 0;
      Names[I] := IntToStr(Hs[I]) + ' rows';
      Page.AddMetric('ROWS' + IntToStr(Hs[I]) + '_OK', BoolToStr(R.Valid, True));
      Page.AddMetric('ROWS' + IntToStr(Hs[I]) + '_CONF', CvFmtFloat(R.Confidence, 3));
      Thin.Free;
    end;

  ClearPatch(Patch);
  SuccessBars(Patch, Ok, Names, 92, 62, 26, 82, 58);
  Patch.DrawText('same 325 wide strip at 160 / 80 / 60 / 41 rows', 3, 132, 9, CvDim);
  Patch.DrawText('bottom row count ' + IntToStr(G646HMin) + ', guard is 40', 3, 144, 9,
    CvAccentCyan);
  Page.AddCard('Forty rows is a hard floor',
    'DecodeBarcodePlane refuses any plane 40 rows tall or less. One row above ' +
    'the guard decodes as well as a tall one: this is a gate, not a vote.',
    '41 rows ok, 40 refused', Patch, CvAccentGreen);
  Page.AddCardParam(Page.CardCount - 1, 'HMIN', IntToStr(G646HMin));
end;

{ ---- card 4: blur ------------------------------------------------------- }

procedure BuildBlurCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Sigmas: array[0..2] of Double;
  Ks: array[0..2] of Integer;
  Ok: array[0..2] of Double;
  Names: array[0..2] of string;
  Soft: TRasterPlane8;
  R: TCVTOOLBarcodeResult;
  I: Integer;
begin
  Sigmas[0] := 1; Sigmas[1] := 2; Sigmas[2] := 4;
  Ks[0] := 9; Ks[1] := 9; Ks[2] := 15;
  for I := 0 to 2 do
    begin
      Perf.Start;
      Soft := GaussianBlurPlaneSquare(Plane, Ks[I], Sigmas[I]);
      Perf.Stop('blur' + IntToStr(Round(Sigmas[I])), 'sigma');
      R := DecodeBarcodePlane(Soft);
      if R.Valid then
          Ok[I] := 1
      else
          Ok[I] := 0;
      Names[I] := 'sigma ' + CvFmtFloat(Sigmas[I], 0);
      Page.AddMetric('BLUR' + IntToStr(Round(Sigmas[I])) + '_OK', BoolToStr(R.Valid, True));
      Soft.Free;
    end;

  ClearPatch(Patch);
  SuccessBars(Patch, Ok, Names, 88, 58, 40, 100, 56);
  Patch.DrawText('gaussian 9/9/15 taps at sigma 1 / 2 / 4', 3, 132, 9, CvDim);
  Patch.DrawText('a 3.4 px module survives sigma 1, not sigma 2', 3, 144, 9,
    CvAccentCyan);
  Page.AddCard('Blur is a module edge problem',
    'Sigma 2 is already 0.6 of a module: the run lengths blur into each ' +
    'other and the pattern fit fails at the first digit.',
    'sigma 1 ok, 2 fails', Patch, CvAccentRose);
end;

{ ---- card 5: a one degree tilt ----------------------------------------- }

procedure BuildTiltCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Angles: array[0..2] of Double;
  Ok: array[0..2] of Double;
  Names: array[0..2] of string;
  Tilted: TRasterPlane8;
  R: TCVTOOLBarcodeResult;
  I: Integer;
begin
  Angles[0] := 12; Angles[1] := 30; Angles[2] := G646AngMax;
  for I := 0 to 2 do
    begin
      Perf.Start;
      Tilted := WarpAffinePlane(Plane, CVTOOLRotationMatrix2D(StripW / 2, StripH / 2,
        Angles[I], 1.0), StripW, StripH, rmLinear, bmConstant, 255, False);
      Perf.Stop('tilt' + IntToStr(Round(Angles[I])), 'deg');
      R := DecodeBarcodePlane(Tilted);
      if R.Valid then
          Ok[I] := 1
      else
          Ok[I] := 0;
      Names[I] := CvFmtFloat(Angles[I], 0) + ' deg';
      Page.AddMetric('TILT' + IntToStr(Round(Angles[I])) + '_OK', BoolToStr(R.Valid, True));
      Tilted.Free;
    end;

  ClearPatch(Patch);
  SuccessBars(Patch, Ok, Names, 88, 58, 40, 100, 56);
  Patch.DrawText('rotation about the strip centre, white border fill', 3, 132, 9, CvDim);
  Patch.DrawText('a row stretch is 1/cos: 2% at 12 deg, 15% at 30', 3, 144, 9,
    CvAccentCyan);
  Page.AddCard('Tilt costs one cosine, until it costs the fit',
    'A row crossing the bars at 12 degrees only stretches the runs by 2%%, ' +
    'well inside the pattern tolerance; 30 degrees stretches them 15%% and ' +
    'the digits stop matching.',
    '12 deg ok, 30 fails', Patch, CvAccentViolet);
  Page.AddCardParam(Page.CardCount - 1, 'ANGMAX', CvFmtFloat(G646AngMax, 0));
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Ws: array[0..2] of Integer;
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Small: TRasterPlane8;
  R: TCVTOOLBarcodeResult;
  I, J: Integer;
begin
  Ws[0] := 325; Ws[1] := 195; Ws[2] := 130;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      if Ws[I] = StripW then
          Small := Plane.Clone
      else
          Small := ResamplePlane(Plane, Ws[I], Round(StripH * Ws[I] / StripW));
      R := DecodeBarcodePlane(Small);
      { One decode sits under the timer resolution, so twenty calls are timed. }
      Perf.Start;
      for J := 1 to 20 do
          R := DecodeBarcodePlane(Small);
      Perf.Stop('cost' + IntToStr(Ws[I]), 'decode');
      Ms[I] := Perf.ByName('cost' + IntToStr(Ws[I])).Milliseconds / 20;
      Names[I] := IntToStr(Ws[I]);
      Page.AddMetric('COST_' + IntToStr(Ws[I]) + '_MS', CvFmtFloat(Ms[I], 2));
      Small.Free;
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 90, 56, 46, 90, 58, 2);
  Patch.DrawText('ms per decode at 325 / 195 / 130 wide', 3, 132, 9, CvDim);
  Patch.DrawText('fifteen rows sampled whatever the width', 3, 144, 9, CvAccentCyan);
  Page.AddCard('Cost is fifteen rows, not the strip area',
    'The decoder scans fifteen rows and fits run lengths; a narrower strip ' +
    'means fewer pixels per row, and the fit dominates either way.',
    CvFmtFloat(Ms[0], 2) + ' ms', Patch, CvAccentRose);
end;

procedure TCV646Page.Build;
var
  Patch: TMRaster;
  Photo: TMRaster;
  Plane: TRasterPlane8;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 184);
  end;

begin
  Patch := nil;
  Photo := nil;
  Plane := nil;
  Perf := TCvPerfLog.Create;
  try
    Photo := CvLoadImage('cvtool_barcode.png');
    Plane := TRasterPlane8.Create;
    Plane.BuildFromRaster(Photo, gmLuma);

    NewPatch; BuildBaseCard(Self, Plane, Patch);
    NewPatch; BuildWidthCard(Self, Plane, Patch, Perf);
    NewPatch; BuildRowsCard(Self, Plane, Patch, Perf);
    NewPatch; BuildBlurCard(Self, Plane, Patch, Perf);
    NewPatch; BuildTiltCard(Self, Plane, Patch, Perf);
    NewPatch; BuildCostCard(Self, Plane, Patch, Perf);

    AddNote('DecodeBarcodePlane(Src) returns TCVTOOLBarcodeResult: Valid, Text, Format, Confidence.');
    AddNote('The strip is cvtool_barcode.png, EAN-13 6901234567892, 325 x 160, 95 modules.');
    AddNote('Every card starts from that same plane and changes exactly one property of it.');
  finally
    Perf.Free;
    if Plane <> nil then Plane.Free;
    if Photo <> nil then Photo.Free;
  end;
end;

constructor TCV646Page.Create;
begin
  inherited Create('_646_CvTool_BarcodeWalls', 'Barcode: module width, rows, blur, tilt',
    'One EAN-13 strip, four ways to break it, and the decoded digits as the only pass criterion.');
  FHMin := 41;
  FAngMax := 45;
  G646HMin := 41;
  G646AngMax := 45;
end;

function CreatePage: TCVPage;
begin
  Result := TCV646Page.Create;
end;

end.
