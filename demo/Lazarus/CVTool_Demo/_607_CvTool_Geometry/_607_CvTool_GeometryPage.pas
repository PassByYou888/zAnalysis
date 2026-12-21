unit _607_CvTool_GeometryPage;

{
  _607 - resampling and geometric transforms.

  Two families share one page because they answer the same question: what
  happens to a pixel grid when the geometry changes.

    cards 1..4  a 96x96 crop blown up four times by the four resize methods.
                Upscaling is the honest test: downscaling hides the method,
                because the browser/bitmap scaler in the card would blur the
                evidence away anyway.
    card 5      PyrDown of the full plate, i.e. the gaussian then decimate path
                that ORB, SIFT and every pyramid detector use.
    card 6      PyrUp of card 5, so the round trip blur is visible next to the
                original.
    card 7      WarpAffine with CVTOOLRotationMatrix2D, the same matrix helper
                cv::getRotationMatrix2D exposes.
    card 8      RemapPlane through a sine map pair, the primitive every lens or
                distortion correction is built from.
}


{
  Ported from S:\CVTool_Demo\_607_CvTool_Geometry\CV607Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.Pyr,
  Z.MemoryRaster.CVTOOL.Remap,
  Z.MemoryRaster.CVTOOL.Warp,
  _607_CvTool_GeometryResizeApi,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV607Page = class(TCVPage)
  private
    { Crop window, upscale factor, rotation angle and the sine field are the four
      numbers this page is really about; each one drives the cards below it. }
    FCrop: Integer;
    FScale: Integer;
    FAngle: Double;
    FAmp: Double;
    FPeriod: Double;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV607Page.Create;
begin
  inherited Create('_607_CvTool_Geometry', 'Resample and warp',
    'Four resize methods at 4x, a pyramid round trip, an affine rotation and a sine remap.');
  FCrop := 64;
  FScale := 4;
  FAngle := 30;
  FAmp := 14;
  FPeriod := 90;
end;

procedure TCV607Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  case Index of
    0: if SameText(Name, 'CROP') then
           FCrop := EnsureRange(StrToIntDef(V, 64), 32, 96);
    1, 2, 3: if SameText(Name, 'SCALE') then
           FScale := EnsureRange(StrToIntDef(V, 4), 2, 6);
    6: if SameText(Name, 'ANGLE') then
           FAngle := EnsureRange(StrToFloatDef(V, 30), -180, 180);
    7:
      begin
        if SameText(Name, 'AMP') then
            FAmp := EnsureRange(StrToFloatDef(V, 14), 0, 40)
        else if SameText(Name, 'PERIOD') then
            FPeriod := EnsureRange(StrToFloatDef(V, 90), 30, 300);
      end;
  end;
end;

{ Copies a rectangle out of a plane.  Out of range source pixels are clamped, so
  the caller may ask for a window that hangs over the edge without a guard. }
function CropPlane(const Src: TRasterPlane8;
  const X0, Y0, W, H: Integer): TRasterPlane8;
var
  X, Y, Sx, Sy: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(W, H, 0);
  for Y := 0 to H - 1 do
    for X := 0 to W - 1 do
    begin
      Sx := X0 + X;
      Sy := Y0 + Y;
      if Sx < 0 then
          Sx := 0;
      if Sy < 0 then
          Sy := 0;
      if Sx >= Src.Width then
          Sx := Src.Width - 1;
      if Sy >= Src.Height then
          Sy := Src.Height - 1;
      Result.Pixel[X, Y] := Src.Pixel[Sx, Sy];
    end;
end;

{ Mean squared error between two planes, in grey levels. }
function MeanSquaredError(const A, B: TRasterPlane8): Double;
var
  X, Y, D: Integer;
  RowA, RowB: PByteArray;
  Sum: Int64;
begin
  Result := 0;
  if (A = nil) or (B = nil) or A.IsEmpty or B.IsEmpty then
      Exit;
  if (A.Width <> B.Width) or (A.Height <> B.Height) then
      Exit;
  Sum := 0;
  for Y := 0 to A.Height - 1 do
  begin
    RowA := PByteArray(A.ScanLine[Y]);
    RowB := PByteArray(B.ScanLine[Y]);
    for X := 0 to A.Width - 1 do
    begin
      D := Integer(RowA^[X]) - Integer(RowB^[X]);
      Sum := Sum + Int64(D) * D;
    end;
  end;
  Result := Sum / (A.Width * A.Height);
end;

function PSNR(const A, B: TRasterPlane8): Double;
var
  Mse: Double;
begin
  Mse := MeanSquaredError(A, B);
  if Mse <= 0 then
      Exit(99);
  Result := 10 * Log10((255 * 255) / Mse);
end;

procedure TCV607Page.Build;
var
  Src: TMRaster;
  Plane, Crop, UpN, UpL, UpC, Down, UpAgain: TRasterPlane8;
  MapX, MapY: TCVTOOLFloatMap;
  Remapped: TRasterPlane8;
  M: TCVTOOLAffineMatrix;
  Perf: TCvPerfLog;
  RtPsnr: Double;
  X, Y: Integer;
  Amp, K: Double;
begin
  Src := nil;
  Plane := nil;
  Crop := nil;
  UpN := nil;
  UpL := nil;
  UpC := nil;
  Down := nil;
  UpAgain := nil;
  MapX := nil;
  MapY := nil;
  Remapped := nil;
  Perf := TCvPerfLog.Create;
  try
    Src := CvLoadImage('cvtool_lena.png');
    Plane := TRasterPlane8.Create;
    Plane.BuildFromRaster(Src, gmLuma);
    { The hat brim carries the strongest diagonal edge on the plate, so a 96 px
      window over it is where interpolation differences are largest. }
    Crop := CropPlane(Plane, 216, 104, FCrop, FCrop);

    AddCard('Crop ' + IntToStr(FCrop) + ' px',
      'A ' + IntToStr(FCrop) + 'x' + IntToStr(FCrop) + ' window over the hat brim: one hard diagonal edge and fine texture. Cards 2..4 blow this up ' +
      IntToStr(FScale) + ' times, then the card box magnifies it again.',
      IntToStr(FCrop) + ' x ' + IntToStr(FCrop) + ' source', Crop.ToRaster, CvAccent, True);
    AddCardParam(CardCount - 1, 'CROP', IntToStr(FCrop));

    Perf.Start;
    UpN := ResizeBySelector(Crop, FCrop * FScale, FCrop * FScale, rsNearest);
    Perf.Stop('resize-nearest', 'x4');
    AddCard('Nearest x' + IntToStr(FScale),
      'Pixel replication: cheapest, and it keeps the samples exactly. The staircase on the brim is the price.',
      CvFmtMS(Perf.Item(0).Milliseconds), UpN.ToRaster, CvAccentCyan);
    AddCardParam(CardCount - 1, 'SCALE', IntToStr(FScale));

    Perf.Start;
    UpL := ResizeBySelector(Crop, FCrop * FScale, FCrop * FScale, rsLinear);
    Perf.Stop('resize-linear', 'x4');
    AddCard('Linear x' + IntToStr(FScale),
      'Bilinear: the staircase becomes a ramp, texture softens. This is the default of every resize entry point.',
      CvFmtMS(Perf.Item(1).Milliseconds), UpL.ToRaster, CvAccentCyan);
    AddCardParam(CardCount - 1, 'SCALE', IntToStr(FScale));

    Perf.Start;
    UpC := ResizeBySelector(Crop, FCrop * FScale, FCrop * FScale, rsCubic);
    Perf.Stop('resize-cubic', 'x4');
    AddCard('Cubic x' + IntToStr(FScale),
      'Bicubic: a wider kernel than bilinear, so texture survives better and the edge stays sharper. Slightly more ringing.',
      CvFmtMS(Perf.Item(2).Milliseconds), UpC.ToRaster, CvAccentCyan);
    AddCardParam(CardCount - 1, 'SCALE', IntToStr(FScale));

    Perf.Start;
    Down := PyrDownPlane(Plane);
    Perf.Stop('pyr-down', 'gaussian then decimate');
    AddCard('PyrDown half',
      'Gaussian blur followed by decimation, which is why the result is not the same as a plain 2x downscale: the blur kills the aliasing first.',
      IntToStr(Down.Width) + ' x ' + IntToStr(Down.Height), Down.ToRaster, CvAccentGreen);

    Perf.Start;
    UpAgain := PyrUpPlane(Down);
    Perf.Stop('pyr-up', 'expand then blur');
    RtPsnr := PSNR(Plane, UpAgain);
    AddCard('PyrUp round trip',
      'Expand then blur again. The round trip is lossy by construction; the score is against the original 512x512 plate.',
      'PSNR ' + CvFmtFloat(RtPsnr, 2) + ' dB', UpAgain.ToRaster, CvAccentGreen);

    Perf.Start;
    M := CVTOOLRotationMatrix2D(Plane.Width / 2, Plane.Height / 2, FAngle, 1);
    Remapped := WarpAffinePlane(Plane, M, Plane.Width, Plane.Height, rmLinear, bmConstant, 0, True);
    Perf.Stop('warp-rotate30', 'rmLinear bmConstant');
    AddCard('Warp rotate ' + CvFmtFloat(FAngle, 0),
      'CVTOOLRotationMatrix2D then WarpAffinePlane with InverseMap: the matrix maps source onto destination, so the sampler needs its inverse.',
      CvFmtMS(Perf.Item(5).Milliseconds), Remapped.ToRaster, CvAccentRose);
    AddCardParam(CardCount - 1, 'ANGLE', CvFmtFloat(FAngle, 0));

    { Sine remap: a separable displacement field, the primitive behind lens and
      page dewarp.  Amplitude and period are chosen so the bend is obvious but
      the source stays inside the frame. }
    Amp := FAmp;
    K := 2 * Pi / FPeriod;
    MapX := TCVTOOLFloatMap.Create;
    MapY := TCVTOOLFloatMap.Create;
    MapX.SetSize(Plane.Width, Plane.Height, 0);
    MapY.SetSize(Plane.Width, Plane.Height, 0);
    for Y := 0 to Plane.Height - 1 do
      for X := 0 to Plane.Width - 1 do
        begin
          MapX.Value[X, Y] := X + Amp * Sin(Y * K);
          MapY.Value[X, Y] := Y + Amp * Sin(X * K);
        end;
    Perf.Start;
    Remapped := nil;
    Remapped := RemapPlane(Plane, MapX, MapY, rmLinear, bmReplicate, 0);
    Perf.Stop('remap-sine', 'rmLinear bmReplicate');
    AddCard('Sine remap',
      'RemapPlane through a sine displacement pair, sampled bilinearly with replicate border. This is the shape a lens or page dewarp model produces.',
      'amp ' + CvFmtFloat(FAmp, 0) + '  period ' + CvFmtFloat(FPeriod, 0), Remapped.ToRaster, CvAccentRose);
    AddCardParam(CardCount - 1, 'AMP', CvFmtFloat(FAmp, 0));
    AddCardParam(CardCount - 1, 'PERIOD', CvFmtFloat(FPeriod, 0));

    AddTag('Family');
    AddTag('Resize');
    AddTag('Pyr');
    AddTag('Warp');
    AddTag('Remap');

    AddMetric('NEAREST_MS', CvFmtFloat(Perf.Item(0).Milliseconds, 1));
    AddMetric('LINEAR_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('CUBIC_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('PYRDOWN_MS', CvFmtFloat(Perf.Item(3).Milliseconds, 1));
    AddMetric('PYRUP_MS', CvFmtFloat(Perf.Item(4).Milliseconds, 1));
    AddMetric('WARP_ROTATE_MS', CvFmtFloat(Perf.Item(5).Milliseconds, 1));
    AddMetric('REMAP_SINE_MS', CvFmtFloat(Perf.Item(6).Milliseconds, 1));
    AddMetric('PYR_ROUNDTRIP_PSNR', CvFmtFloat(RtPsnr, 2));
    AddMetric('TOTAL_ALGORITHM_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('rmArea is reachable through the same adapter but is not shown: it only averages when shrinking, and on a 4x upscale it reduces to nearest.');
    AddNote('WarpAffinePlane takes the forward matrix and InverseMap=True; passing a pre inverted matrix with InverseMap=False is the other legal form.');
    AddNote('Both remap maps must have the same size, and that size becomes the destination size; the destination is never guessed.');
  finally
    if Remapped <> nil then DisposeObject(Remapped);
    if MapY <> nil then DisposeObject(MapY);
    if MapX <> nil then DisposeObject(MapX);
    if UpAgain <> nil then DisposeObject(UpAgain);
    if Down <> nil then DisposeObject(Down);
    if UpC <> nil then DisposeObject(UpC);
    if UpL <> nil then DisposeObject(UpL);
    if UpN <> nil then DisposeObject(UpN);
    if Crop <> nil then DisposeObject(Crop);
    if Plane <> nil then DisposeObject(Plane);
    if Src <> nil then DisposeObject(Src);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV607Page.Create;
end;

end.
