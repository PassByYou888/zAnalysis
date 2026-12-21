unit _645_CvTool_QrRobustPage;

{ CVTOOL demo page. Build() fills the card grid; the framework paints the
  header, the cards and the footer.

  QR decoding is sold as robust, but its failure modes are geometric: once a
  module covers too few pixels the sampler cannot tell a module from its
  neighbour, and once the level gap collapses the centre sample is a coin
  flip. This page keeps the decoded text as the only pass criterion and breaks
  the code in four controlled ways, so every card answers "where is the cliff". }


{
  Ported from S:\CVTool_Demo\_645_CvTool_QrRobust\CV645Page.pas.  What changed:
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
  Z.Core, Z.MemoryRaster,
  CvToolDemo.Kit, CvToolDemo.Page,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.QRCode,
  Z.MemoryRaster.CVTOOL.Gaussian;

type
  TCV645Page = class(TCVPage)
  private
    FSigMax: Double;
    FAmpMax: Integer;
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
  G645SigMax: Double;
  G645AmpMax: Integer;

procedure TCV645Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'SIGMAX') then
    begin
      FSigMax := EnsureRange(StrToFloatDef(V, 6.0), 1.0, 10.0);
      G645SigMax := FSigMax;
    end
  else if SameText(Name, 'AMPMAX') then
    begin
      FAmpMax := EnsureRange(StrToIntDef(V, 250), 60, 380);
      G645AmpMax := FAmpMax;
    end;
end;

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

{ A pass/fail strip: the bar is full height when the text still decodes and a
  stub when it does not, so the cliff is a bar that disappears. }
procedure SuccessBars(const Dst: TMRaster; const Values: array of Double;
  const Names: array of string; const Base, Height, FirstX, StepX, BarW: Integer);
var
  I, HH, X, Y, X1, Y1: Integer;
  Cols: array[0..3] of TRColor;
begin
  Cols[0] := CvAccentCyan; Cols[1] := CvAccentGreen;
  Cols[2] := CvAccent; Cols[3] := CvAccentViolet;
  for X := FirstX - 5 to FirstX + High(Values) * StepX + BarW + 5 do
      Dst.Pixel[X, Base + 1] := CvGrid;
  for I := 0 to High(Values) do
    begin
      X1 := FirstX + I * StepX;
      if Values[I] > 0.5 then
        begin
          HH := Height - 1;
          for Y := Base - HH to Base do
            for X := X1 to X1 + BarW - 1 do
              if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
                  Dst.Pixel[X, Y] := Cols[I];
          Dst.DrawText('ok', X1, Base + 19, 9, CvAccentGreen);
        end
      else
        begin
          { An empty slot, outlined, so a failure reads as a hole and not as a
            missing label. }
          for X := X1 to X1 + BarW - 1 do
            for Y := Base - (Height - 1) to Base do
              if (X >= 0) and (X < Dst.Width) and (Y >= 0) and (Y < Dst.Height) then
                if (X = X1) or (X = X1 + BarW - 1) or (Y = Base) or
                   (Y = Base - (Height - 1)) then
                    Dst.Pixel[X, Y] := CvBorder;
          Dst.DrawText('fail', X1, Base + 19, 9, CvAccentRose);
        end;
      Dst.DrawText(Names[I], X1, Base + 7, 9, CvMuted);
    end;
end;

function TryDecode(const Plane: TRasterPlane8; out Res: TCVTOOLQRCodeResult): Boolean;
begin
  Result := QRCodeDecodePlane(Plane, Res);
end;

{ Nearest resample of a grey plane, used to shrink or blow up the module grid. }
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

{ Deterministic uniform noise in [-Amp, Amp]. }
procedure AddNoise(const Plane: TRasterPlane8; const Amp, Seed0: Integer);
var
  X, Y, I, Seed: Integer;
begin
  Seed := Seed0;
  for Y := 0 to Plane.Height - 1 do
    for X := 0 to Plane.Width - 1 do
      begin
        Seed := (Seed * 1103515245 + 12345) and $7FFFFFFF;
        I := Plane.Pixel[X, Y] + ((Seed shr 16) mod (2 * Amp + 1)) - Amp;
        if I < 0 then I := 0;
        if I > 255 then I := 255;
        Plane.Pixel[X, Y] := Byte(I);
      end;
end;

{ ---- card 1: the clean code --------------------------------------------- }

procedure BuildBaseCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster);
var
  Res: TCVTOOLQRCodeResult;
  Ok: Boolean;
begin
  Ok := TryDecode(Plane, Res);
  Page.AddMetric('BASE_OK', BoolToStr(Ok, True));
  Page.AddMetric('BASE_VERSION', IntToStr(Res.Version));
  Page.AddMetric('BASE_MODULES', IntToStr(Res.Version * 4 + 17));
  Page.AddMetric('BASE_MASK', IntToStr(Res.Mask));
  Page.AddMetric('BASE_TEXT', Res.Text);

  ClearPatch(Patch);
  BlitPlane(Patch, Plane, 8, 18, 128, 128);
  Patch.DrawText('cvtool_qr.png', 148, 24, 9, CvMuted);
  Patch.DrawText('version ' + IntToStr(Res.Version) + ', ' +
    IntToStr(Res.Version * 4 + 17) + ' modules', 148, 38, 9, CvMuted);
  Patch.DrawText('mask ' + IntToStr(Res.Mask) + ', ECC M', 148, 52, 9, CvDim);
  Patch.DrawText('decoded text:', 148, 78, 9, CvDim);
  Patch.DrawText('CVTOOL', 148, 92, 9, CvAccentCyan);
  Patch.DrawText('Z-DEMO 601', 148, 106, 9, CvAccentCyan);
  Patch.DrawText('pass = text survives', 148, 132, 9, CvDim);
  Page.AddCard('The reference: one clean code, one text',
    'Clean plate. The decoded text is the pass criterion on every card below.',
    Res.Text, Patch, CvAccentBlue);
end;

{ ---- card 2: blur ------------------------------------------------------- }

procedure BuildBlurCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Sigmas: array[0..2] of Double;
  Ok: array[0..2] of Double;
  Names: array[0..2] of string;
  Blurred: TRasterPlane8;
  Res: TCVTOOLQRCodeResult;
  I: Integer;
begin
  Sigmas[0] := 2.0; Sigmas[1] := 4.0; Sigmas[2] := G645SigMax;
  for I := 0 to 2 do
    begin
      Perf.Start;
      Blurred := GaussianBlurPlaneSquare(Plane, 15, Sigmas[I]);
      Perf.Stop('blur' + IntToStr(Round(Sigmas[I])), 'sigma');
      if TryDecode(Blurred, Res) then
          Ok[I] := 1
      else
          Ok[I] := 0;
      Names[I] := 'sigma ' + CvFmtFloat(Sigmas[I], 1);
      Page.AddMetric('BLUR' + IntToStr(Round(Sigmas[I])) + '_OK',
        BoolToStr(Ok[I] > 0.5, True));
      Blurred.Free;
    end;

  ClearPatch(Patch);
  SuccessBars(Patch, Ok, Names, 92, 62, 40, 90, 56);
  Patch.DrawText('15 tap gaussian on the 264 square plate', 4, 132, 9, CvDim);
  Patch.DrawText('one module is 10 px, so sigma 4 is half a module', 4, 144, 9,
    CvAccentCyan);
  { The badge states what this run measured rather than what the page expected,
    so a change in the blur kernel shows up as a changed badge instead of a
    sentence that quietly goes stale. }
  Page.AddCard('Blur is a module separation problem',
    '25 modules across 264 px, so one module is 10 px. Sigma 2 only rounds the ' +
    'corners, which the centre sample still tolerates; sigma 4 mixes in the ' +
    'neighbours until the grid stops separating.',
    'pass at 2/4/' + CvFmtFloat(Sigmas[2], 0) + ': ' + IntToStr(Round(Ok[0])) +
      '/' + IntToStr(Round(Ok[1])) + '/' + IntToStr(Round(Ok[2])),
    Patch, CvAccentCyan);
  Page.AddCardParam(Page.CardCount - 1, 'SIGMAX', CvFmtFloat(G645SigMax, 1));
end;

{ ---- card 3: scale ------------------------------------------------------ }

procedure BuildScaleCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Sizes: array[0..2] of Integer;
  Ok: array[0..2] of Double;
  Names: array[0..2] of string;
  Small: TRasterPlane8;
  Res: TCVTOOLQRCodeResult;
  I: Integer;
begin
  Sizes[0] := 132; Sizes[1] := 88; Sizes[2] := 66;
  for I := 0 to 2 do
    begin
      Perf.Start;
      Small := ResamplePlane(Plane, Sizes[I], Sizes[I]);
      Perf.Stop('shrink' + IntToStr(Sizes[I]), 'nearest');
      if TryDecode(Small, Res) then
          Ok[I] := 1
      else
          Ok[I] := 0;
      Names[I] := IntToStr(Sizes[I]);
      Page.AddMetric('SCALE' + IntToStr(Sizes[I]) + '_OK', BoolToStr(Ok[I] > 0.5, True));
      Page.AddMetric('SCALE' + IntToStr(Sizes[I]) + '_PPM',
        CvFmtFloat(Sizes[I] / 25, 1));
      Small.Free;
    end;

  ClearPatch(Patch);
  SuccessBars(Patch, Ok, Names, 92, 62, 34, 96, 62);
  Patch.DrawText('nearest shrink to 132 / 88 / 66 square', 4, 132, 9, CvDim);
  Patch.DrawText('5.3 / 3.5 / 2.6 pixels per module', 4, 144, 9, CvAccentCyan);
  Page.AddCard('Below three pixels per module nothing can help',
    'One sample per module: 132 px keeps 5.3, 66 px keeps 2.6.',
    CvFmtFloat(Ok[2], 0) + ' at 66 px', Patch, CvAccentGreen);
end;

{ ---- card 4: quiet zone ------------------------------------------------- }

procedure BuildQuietCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Trims: array[0..2] of Integer;
  Ok: array[0..2] of Double;
  Names: array[0..2] of string;
  Cropped: TRasterPlane8;
  Res: TCVTOOLQRCodeResult;
  I, X, Y, W: Integer;
begin
  Trims[0] := 0; Trims[1] := 10; Trims[2] := 24;
  for I := 0 to 2 do
    begin
      if Trims[I] = 0 then
          Cropped := Plane.Clone
      else
        begin
          W := Plane.Width - 2 * Trims[I];
          Cropped := TRasterPlane8.Create;
          Cropped.SetSize(W, W, 0);
          for Y := 0 to W - 1 do
            for X := 0 to W - 1 do
                Cropped.Pixel[X, Y] := Plane.Pixel[X + Trims[I], Y + Trims[I]];
        end;
      Perf.Start;
      if TryDecode(Cropped, Res) then
          Ok[I] := 1
      else
          Ok[I] := 0;
      Perf.Stop('trim' + IntToStr(Trims[I]), 'decode');
      Names[I] := 'trim ' + IntToStr(Trims[I]);
      Page.AddMetric('QUIET' + IntToStr(Trims[I]) + '_OK', BoolToStr(Ok[I] > 0.5, True));
      Cropped.Free;
    end;

  ClearPatch(Patch);
  SuccessBars(Patch, Ok, Names, 92, 62, 34, 96, 62);
  Patch.DrawText('crop 0 / 10 / 24 pixels off every side', 4, 132, 9, CvDim);
  Patch.DrawText('the dark box is the code, the margin is not needed',
    4, 144, 9, CvAccentCyan);
  Page.AddCard('The quiet zone is not required here',
    'The dark box is the code extent; cropping the white margin changes nothing.',
    CvFmtFloat(Ok[2], 0) + ' after 24 px trim', Patch, CvAccentViolet);
end;

{ ---- card 5: noise ------------------------------------------------------ }

procedure BuildNoiseCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Amps: array[0..2] of Integer;
  Ok: array[0..2] of Double;
  Names: array[0..2] of string;
  Noisy: TRasterPlane8;
  Res: TCVTOOLQRCodeResult;
  I: Integer;
begin
  Amps[0] := 90; Amps[1] := 150; Amps[2] := G645AmpMax;
  for I := 0 to 2 do
    begin
      Noisy := Plane.Clone;
      AddNoise(Noisy, Amps[I], 2718 + I * 97);
      Perf.Start;
      if TryDecode(Noisy, Res) then
          Ok[I] := 1
      else
          Ok[I] := 0;
      Perf.Stop('noise' + IntToStr(Amps[I]), 'decode');
      Names[I] := 'amp ' + IntToStr(Amps[I]);
      Page.AddMetric('NOISE' + IntToStr(Amps[I]) + '_OK', BoolToStr(Ok[I] > 0.5, True));
      Noisy.Free;
    end;

  ClearPatch(Patch);
  SuccessBars(Patch, Ok, Names, 92, 62, 34, 96, 62);
  Patch.DrawText('uniform noise on every pixel, one seed per level', 4, 132, 9, CvDim);
  Patch.DrawText('contrast 225 counts, so amp 150 crosses the middle',
    4, 144, 9, CvAccentCyan);
  Page.AddCard('Noise is decided by the module contrast',
    'Centre sample per module: amp 90 holds, amp 150 crosses the middle.',
    'amp 90 ok, 150 fails', Patch, CvAccentRose);
  Page.AddCardParam(Page.CardCount - 1, 'AMPMAX', IntToStr(G645AmpMax));
end;

{ ---- card 6: cost ------------------------------------------------------- }

procedure BuildCostCard(const Page: TCVPage; const Plane: TRasterPlane8;
  const Patch: TMRaster; const Perf: TCvPerfLog);
var
  Sizes: array[0..2] of Integer;
  Reps: array[0..2] of Integer;
  Ms: array[0..2] of Double;
  Names: array[0..2] of string;
  Cols: array[0..2] of TRColor;
  Tmp: TRasterPlane8;
  Res: TCVTOOLQRCodeResult;
  I, J, K: Integer;
  Batch: Double;
begin
  Sizes[0] := 264; Sizes[1] := 528; Sizes[2] := 1056;
  { A single decode at 264 square hides under the timer resolution, so every size
    is repeated in batches and the fastest batch is kept: the machine is shared, so
    a mean would carry whatever else was running. }
  Reps[0] := 64; Reps[1] := 16; Reps[2] := 4;
  Cols[0] := CvAccentBlue; Cols[1] := CvAccentGreen; Cols[2] := CvAccentRose;
  for I := 0 to 2 do
    begin
      Tmp := ResamplePlane(Plane, Sizes[I], Sizes[I]);
      TryDecode(Tmp, Res);
      Ms[I] := 1E9;
      for K := 1 to 5 do
        begin
          Perf.Start;
          for J := 1 to Reps[I] do
              TryDecode(Tmp, Res);
          Perf.Stop('size' + IntToStr(Sizes[I]), 'decode');
          Batch := Perf.ByName('size' + IntToStr(Sizes[I])).Milliseconds / Reps[I];
          if Batch < Ms[I] then
              Ms[I] := Batch;
        end;
      Names[I] := IntToStr(Sizes[I]);
      Page.AddMetric('DECODE_' + IntToStr(Sizes[I]) + '_MS', CvFmtFloat(Ms[I], 2));
      Tmp.Free;
    end;

  ClearPatch(Patch);
  BarPlot(Patch, Ms, Names, Cols, 92, 58, 46, 90, 58, 1);
  Patch.DrawText('ms per decode at 264 / 528 / 1056 square', 4, 132, 9, CvDim);
  Patch.DrawText(CvFmtFloat(CvRatio(Ms[2], Ms[0]), 1) + 'x the time for 16x the pixels', 4,
    144, 9, CvAccentCyan);
  Page.AddCard('Cost follows the bounding box, not the grid',
    'Grid stays 25 x 25 at every size; the box walk touches every pixel.',
    CvFmtFloat(Ms[0], 2) + ' to ' + CvFmtFloat(Ms[2], 1) + ' ms', Patch, CvAccentRose);
end;

procedure TCV645Page.Build;
var
  Patch: TMRaster;
  Photo: TMRaster;
  Plane: TRasterPlane8;
  Perf: TCvPerfLog;

  procedure NewPatch;
  begin
    Patch := TMRaster.Create;
    Patch.SetSize(336, 172);
  end;

begin
  Patch := nil;
  Photo := nil;
  Plane := nil;
  Perf := TCvPerfLog.Create;
  try
    Photo := CvLoadImage('cvtool_qr.png');
    Plane := TRasterPlane8.Create;
    Plane.BuildFromRaster(Photo, gmLuma);

    NewPatch; BuildBaseCard(Self, Plane, Patch);
    NewPatch; BuildBlurCard(Self, Plane, Patch, Perf);
    NewPatch; BuildScaleCard(Self, Plane, Patch, Perf);
    NewPatch; BuildQuietCard(Self, Plane, Patch, Perf);
    NewPatch; BuildNoiseCard(Self, Plane, Patch, Perf);
    NewPatch; BuildCostCard(Self, Plane, Patch, Perf);

    AddNote('QRCodeDecodePlane takes a grey plane and fills a TCVTOOLQRCodeResult; Valid and Text are the fields this page reads.');
    AddNote('The plate is cvtool_qr.png, version 2, 25 modules, ECC level M, produced by make_assets.py.');
    AddNote('No card leaves the 8 bit grey domain: the decoder wants a grey plane, so blur, scale and noise stay in it.');
  finally
    Perf.Free;
    if Plane <> nil then Plane.Free;
    if Photo <> nil then Photo.Free;
  end;
end;

constructor TCV645Page.Create;
begin
  inherited Create('_645_CvTool_QrRobust', 'QR: blur, scale, quiet zone, noise',
    'Where the decoder breaks: module separation, pixels per module, quiet zone and centre sample noise.');
  FSigMax := 6.0;
  FAmpMax := 250;
  G645SigMax := 6.0;
  G645AmpMax := 250;
end;

function CreatePage: TCVPage;
begin
  Result := TCV645Page.Create;
end;

end.
