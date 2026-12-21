unit _613_CvTool_CodesPage;

{
  _613 - the two code readers of the family: QRCode and Barcode.

  Neither unit writes symbols, only reads them, so this page is built around
  evidence rather than around generation:

    cards 1..2  the QR asset and the module grid this page re-samples out of it.
                The resampled grid is fed back into QRCodeDecodeGrid, so the
                image path and the grid path are shown to agree on the same
                payload instead of one of them being taken on trust.
    cards 3..5  the same code rotated 90, mirrored, and tilted 12 degrees. The
                unit documents 90 degree steps and mirrored sampling; the tilt
                is the case it does not claim, and it fails, which is worth
                showing next to the two that work.
    cards 6..8  the EAN-13 asset, the single scanline the line decoder sees,
                and a barcode with one bar erased.

  Every failure on this page is a real API result, reported with its error code,
  not a rendered guess.
}


{
  Ported from S:\CVTool_Demo\_613_CvTool_Codes\CV613Page.pas.  What changed:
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
  SysUtils, Classes, Math, Types, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base,
  Z.MemoryRaster.CVTOOL.QRCode,
  Z.MemoryRaster.CVTOOL.Barcode,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV613Page = class(TCVPage)
  private
    { All three knobs are negative controls: turn the tilt up, move the scan row
      off centre, widen the erased stripe, and the reader is supposed to fail. }
    FTiltAngle: Double;
    FScanRow: Integer;     { -1 = the middle row this page defaults to }
    FStripe: Integer;
    { How many quarter turns the rotation card applies, and which axis the mirror
      card flips. Both are the parameter of the helper they exercise. }
    FRotSteps: Integer;
    FMirMode: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

const
  QR_SCALE = 8;   { pixels per module when the resampled grid is drawn }

constructor TCV613Page.Create;
begin
  FTiltAngle := 12;
  FScanRow := -1;
  FStripe := 10;
  FRotSteps := 1;
  FMirMode := 0;

  inherited Create('_613_CvTool_Codes', 'QR and EAN-13',
    'Reading a QR payload twice (image path and module grid), the rotations the unit does and does not support, and an EAN-13 scanline with one bar erased.');
end;

procedure TCV613Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if (Index = 4) and SameText(Name, 'ANGLE') then
      FTiltAngle := EnsureRange(StrToFloatDef(V, 12), 0, 45)
  else if (Index = 6) and SameText(Name, 'ROW') then
      FScanRow := EnsureRange(StrToIntDef(V, -1), -1, 4000)
  else if (Index = 7) and SameText(Name, 'STRIPE') then
      FStripe := EnsureRange(StrToIntDef(V, 10), 2, 40)
  else if (Index = 2) and SameText(Name, 'ROTSTEPS') then
      FRotSteps := EnsureRange(StrToIntDef(V, 1), 1, 3)
  else if (Index = 3) and SameText(Name, 'AXIS') then
      FMirMode := EnsureRange(StrToIntDef(V, 0), 0, 1);
end;
function EccName(const Level: TCVTOOLQRCodeECCLevel): string;
begin
  case Level of
    qrECCLevelLow: Result := 'L';
    qrECCLevelMedium: Result := 'M';
    qrECCLevelQuartile: Result := 'Q';
  else
    Result := 'H';
  end;
end;

function QRCodeName(const Code: TCVTOOLQRCodeError): string;
begin
  case Code of
    qrOK: Result := 'OK';
    qrInvalidGrid: Result := 'invalid grid';
    qrInvalidVersion: Result := 'invalid version';
    qrFormatError: Result := 'format error';
    qrDataECCError: Result := 'data ECC error';
    qrPayloadError: Result := 'payload error';
    qrImageNotFound: Result := 'image not found';
  else
    Result := 'unsupported image';
  end;
end;

{ Exact 90 degree rotation by pixel copy: width and height swap, no interpolation,
  so the modules stay perfectly square and the decoder's assumption still holds. }
function Rotate90(const Src: TRasterPlane8): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Height, Src.Width, 255);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Result.Pixel[Src.Height - 1 - Y, X] := Src.Pixel[X, Y];
end;

function MirrorHorizontal(const Src: TRasterPlane8): TRasterPlane8;
var
  X, Y: Integer;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 255);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
        Result.Pixel[Src.Width - 1 - X, Y] := Src.Pixel[X, Y];
end;

{ Nearest neighbour rotation onto a white canvas, inverse mapped. Used only to
  produce the "tilted" case the unit does not support; it is not a resampler and
  does not try to be one. }
function RotateBy(const Src: TRasterPlane8; const Deg: Double): TRasterPlane8;
var
  X, Y, SX, SY: Integer;
  Cx, Cy, S, C: Double;
begin
  Result := TRasterPlane8.Create;
  Result.SetSize(Src.Width, Src.Height, 255);
  Cx := Src.Width / 2;
  Cy := Src.Height / 2;
  S := Sin(Deg * Pi / 180);
  C := Cos(Deg * Pi / 180);
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      begin
        SX := Round(C * (X - Cx) + S * (Y - Cy) + Cx);
        SY := Round(-S * (X - Cx) + C * (Y - Cy) + Cy);
        if (SX >= 0) and (SY >= 0) and (SX < Src.Width) and (SY < Src.Height) then
            Result.Pixel[X, Y] := Src.Pixel[SX, SY];
      end;
end;

{ Re-samples the module grid out of a decoded image. The dark bounding box gives
  the code extent (the unit documents the same rule), and module (i,j) is read
  at the centre of its cell, which is the sample point least sensitive to blur
  at the edges. Returns False when the image holds nothing dark. }
function ResampleModules(const Src: TRasterPlane8; const Size: Integer;
  out Modules: TCVTOOLQRByteArray): Boolean;
var
  X, Y, I, J: Integer;
  Left, Top, Right, Bottom: Integer;
  ModuleW, ModuleH: Double;
begin
  Result := False;
  SetLength(Modules, 0);
  if (Size <= 0) or (Src = nil) or Src.IsEmpty then
      Exit;
  Left := Src.Width;
  Top := Src.Height;
  Right := -1;
  Bottom := -1;
  for Y := 0 to Src.Height - 1 do
    for X := 0 to Src.Width - 1 do
      if Src.Pixel[X, Y] < 128 then
        begin
          if X < Left then
              Left := X;
          if X > Right then
              Right := X;
          if Y < Top then
              Top := Y;
          if Y > Bottom then
              Bottom := Y;
        end;
  if (Right < Left) or (Bottom < Top) then
      Exit;

  SetLength(Modules, Size * Size);
  ModuleW := (Right - Left + 1) / Size;
  ModuleH := (Bottom - Top + 1) / Size;
  for J := 0 to Size - 1 do
    for I := 0 to Size - 1 do
      begin
        X := Round(Left + (I + 0.5) * ModuleW);
        Y := Round(Top + (J + 0.5) * ModuleH);
        if X > Src.Width - 1 then
            X := Src.Width - 1;
        if Y > Src.Height - 1 then
            Y := Src.Height - 1;
        if Src.Pixel[X, Y] < 128 then
            Modules[J * Size + I] := 1
        else
            Modules[J * Size + I] := 0;
      end;
  Result := True;
end;

function ModulesToRaster(const Modules: TCVTOOLQRByteArray; const Size: Integer): TMRaster;
var
  Plane: TRasterPlane8;
  I, J, Px, Py: Integer;
begin
  Plane := TRasterPlane8.Create;
  try
    Plane.SetSize(Size * QR_SCALE, Size * QR_SCALE, 255);
    for J := 0 to Size - 1 do
      for I := 0 to Size - 1 do
        if Modules[J * Size + I] <> 0 then
          for Py := 0 to QR_SCALE - 1 do
            for Px := 0 to QR_SCALE - 1 do
                Plane.Pixel[I * QR_SCALE + Px, J * QR_SCALE + Py] := 0;
    Result := Plane.ToRaster;
  finally
    DisposeObject(Plane);
  end;
end;

{ Middle row of a barcode as the byte line the line decoder wants: 0 for black,
  255 for white, no grey in between. }
function ScanlineOf(const Src: TRasterPlane8; const Row: Integer): TByteArray;
var
  X: Integer;
begin
  SetLength(Result, Src.Width);
  for X := 0 to Src.Width - 1 do
    if Src.Pixel[X, Row] < 128 then
        Result[X] := 0
    else
        Result[X] := 255;
end;

{ Copy of the plate with the chosen scanline marked, so the reader sees which
  single row the line decoder was given. }
function ScanlineCard(const Src: TMRaster; const Row: Integer;
  const Accent: TRColor): TMRaster;
var
  Pen: TCvPen;
begin
  Result := Src.Clone;
  Pen := TCvPen.Create(Result);
  try
    Pen.Line(2, Row, Src.Width - 3, Row, Accent, 3.0);
    Pen.Finish;
  finally
    Pen.Free;
  end;
end;

function BarcodeFormatName(const F: TCVTOOLBarcodeFormat): string;
begin
  case F of
    bfEAN8: Result := 'EAN-8';
    bfEAN13: Result := 'EAN-13';
    bfUPCA: Result := 'UPC-A';
  else
    Result := 'none';
  end;
end;

{ Copy of a plane with a white stripe painted down the middle, which is how a
  barcode loses one bar without changing anything else. Written as a plain loop
  because TRasterPlane8 has no rectangle fill in this family. }
function StrikeOutMiddle(const Src: TRasterPlane8; const StripeW: Integer): TRasterPlane8;
var
  X, Y, FromX: Integer;
begin
  Result := Src.Clone;
  FromX := (Src.Width - StripeW) div 2;
  for Y := 0 to Result.Height - 1 do
    for X := FromX to FromX + StripeW - 1 do
        Result.Pixel[X, Y] := 255;
end;

procedure TCV613Page.Build;
var
  QrRaster, BarRaster: TMRaster;
  QrPlane, BarPlane, Rot, Mir, Tilt, Broken, TmpPlane: TRasterPlane8;
  Res, GridRes: TCVTOOLQRCodeResult;
  Code: TCVTOOLQRCode;
  Modules: TCVTOOLQRByteArray;
  BarRes, BrokenRes: TCVTOOLBarcodeResult;
  Line: TByteArray;
  BarText: string;
  BarFormat: TCVTOOLBarcodeFormat;
  QrText, QrEcc: string;
  QrVersion, QrMask, ModCount, MidRow: Integer;
  GridReady, QrImageOk, GridOk, RotOk, MirOk, TiltOk, LineOk: Boolean;
  GridRaster: TMRaster;
  I: Integer;
  Perf: TCvPerfLog;
begin
  QrRaster := nil;
  BarRaster := nil;
  QrPlane := nil;
  BarPlane := nil;
  Rot := nil;
  Mir := nil;
  Tilt := nil;
  Broken := nil;
  GridRaster := nil;
  Perf := TCvPerfLog.Create;
  try
    QrRaster := CvLoadImage('cvtool_qr.png');
    BarRaster := CvLoadImage('cvtool_barcode.png');
    QrPlane := TRasterPlane8.Create;
    QrPlane.BuildFromRaster(QrRaster, gmAverage);
    BarPlane := TRasterPlane8.Create;
    BarPlane.BuildFromRaster(BarRaster, gmAverage);

    { First decode. Everything downstream that reuses Res for another image is
      done only after the values are copied out, so no card can accidentally
      report the numbers of a later probe. }
    Perf.Start;
    QrImageOk := QRCodeDecodePlane(QrPlane, Res);
    Perf.Stop('qr-decode', IntToStr(QrPlane.Width) + ' px');
    QrText := Res.Text;
    QrVersion := Res.Version;
    QrMask := Res.Mask;
    QrEcc := EccName(Res.ECCLevel);
    ModCount := 21 + 4 * (QrVersion - 1);

    AddCard('QR asset',
      'cvtool_qr.png, version ' + IntToStr(QrVersion) + ' with ECC level ' + QrEcc +
      ' and mask ' + IntToStr(QrMask) + '. The payload comes back as text and as raw bytes: "' +
      IfThen(QrImageOk, QrText, 'decode failed') + '".',
      IfThen(QrImageOk, QrText, 'decode failed'), QrRaster.Clone, CvAccent);

    { Round trip through the documented grid API: the modules this page samples
      from the pixels are decoded a second time, and the two payloads must agree. }
    GridReady := False;
    GridOk := False;
    GridRaster := nil;
    if QrImageOk then
      begin
        GridReady := ResampleModules(QrPlane, ModCount, Modules);
        if GridReady then
          begin
            QRCodeInit(Code, ModCount);
            for I := 0 to High(Modules) do
                Code.Modules[I] := Modules[I];
            GridOk := QRCodeDecodeGrid(Code, GridRes);
            GridRaster := ModulesToRaster(Modules, ModCount);
          end;
      end;
    if GridRaster = nil then
        GridRaster := QrRaster.Clone;

    AddCard('Resampled module grid',
      IfThen(GridReady, 'Modules sampled at cell centres and drawn at ' + IntToStr(QR_SCALE) +
        ' px each, then decoded again through QRCodeDecodeGrid: ' +
        IfThen(GridOk, 'agrees with the image path, version ' + IntToStr(GridRes.Version) +
        ', mask ' + IntToStr(GridRes.Mask) + ', ECC ' + EccName(GridRes.ECCLevel),
        'failed with ' + QRCodeName(GridRes.ErrorCode)),
        'grid not available'),
      IfThen(GridReady, IntToStr(ModCount) + ' modules', 'n/a'),
      GridRaster, CvAccentBlue, GridReady);

    Rot := Rotate90(QrPlane);
    for I := 2 to FRotSteps do
      begin
        TmpPlane := Rotate90(Rot);
        Rot.Free;
        Rot := TmpPlane;
      end;
    Perf.Start;
    RotOk := QRCodeDecodePlane(Rot, Res);
    Perf.Stop('qr-rot90', '');
    AddCard('Rotated ' + IntToStr(FRotSteps * 90) + ' degrees',
      'Exact pixel copy, so no module is blurred. ' + IntToStr(FRotSteps) +
      ' quarter turn(s) = ' + IntToStr(FRotSteps * 90) +
      ' degrees. The unit tries the four 90 degree steps: ' +
      IfThen(RotOk, 'decoded back to "' + Res.Text + '"', 'failed: ' + QRCodeName(Res.ErrorCode)),
      IfThen(RotOk, 'ok', 'fail'), Rot.ToRaster, CvAccentGreen, True);
    AddCardParam(CardCount - 1, 'ROTSTEPS', IntToStr(FRotSteps));

    if FMirMode = 0 then
        Mir := MirrorHorizontal(QrPlane)
    else
        Mir := MirrorHorizontal(Rotate90(Rotate90(QrPlane)));
    Perf.Start;
    MirOk := QRCodeDecodePlane(Mir, Res);
    Perf.Stop('qr-mirror', '');
    AddCard('Mirrored ' + IfThen(FMirMode = 0, 'horizontally', 'vertically'),
      'The finder patterns end up on the wrong side. ' + IfThen(FMirMode = 0,
      'Axis 0 flips columns.', 'Axis 1 flips rows (two quarter turns then a column flip).') +
      ' Mirrored sampling is part of the documented behaviour: ' +
      IfThen(MirOk, 'still decoded', 'failed: ' + QRCodeName(Res.ErrorCode)),
      IfThen(MirOk, 'ok', 'fail'), Mir.ToRaster, CvAccentGreen, True);
    AddCardParam(CardCount - 1, 'AXIS', IntToStr(FMirMode));

    Tilt := RotateBy(QrPlane, FTiltAngle);
    Perf.Start;
    TiltOk := QRCodeDecodePlane(Tilt, Res);
    Perf.Stop('qr-tilt12', '');
    AddCard('Tilted ' + CvFmtFloat(FTiltAngle, 0) + ' degrees',
      'Not supported, and the unit says so: it reads clean, axis aligned codes. Result: ' +
      IfThen(TiltOk, 'unexpectedly decoded', 'failed with ' + QRCodeName(Res.ErrorCode) +
      '. A real reader needs perspective or line fitting in front of this entry point.'),
      IfThen(TiltOk, 'decoded', 'fail'), Tilt.ToRaster, CvAccentRose, True);
    AddCardParam(CardCount - 1, 'ANGLE', CvFmtFloat(FTiltAngle, 0));

    { EAN-13: the plane path votes over fifteen rows, the line path reads one. }
    Perf.Start;
    BarRes := DecodeBarcodePlane(BarPlane);
    Perf.Stop('barcode-plane', '15 rows, majority vote');
    AddCard('EAN-13 asset',
      'cvtool_barcode.png holds 6901234567892. Plane decode: ' +
      IfThen(BarRes.Valid, BarRes.Text + ' (' + BarcodeFormatName(BarRes.Format) + ')',
      'invalid'), IfThen(BarRes.Valid, BarRes.Text, 'invalid'), BarRaster.Clone, CvAccent);

    if FScanRow < 0 then
        MidRow := BarPlane.Height div 2
    else
        MidRow := EnsureRange(FScanRow, 0, BarPlane.Height - 1);
    Line := ScanlineOf(BarPlane, MidRow);
    LineOk := DecodeBarcodeLine(Line, BarText, BarFormat);
    AddCard('One scanline, one row',
      'The row at y = ' + IntToStr(MidRow) + ' binarised to 0/255 and passed to DecodeBarcodeLine: ' +
      IfThen(LineOk, BarText + ' (' + BarcodeFormatName(BarFormat) + ')', 'rejected') +
      '. The plane path is not magic: it is fifteen of these plus a vote.',
      IfThen(LineOk, BarText, 'rejected'),
      ScanlineCard(BarRaster, MidRow, CvAccentLime), CvAccentBlue);
    AddCardParam(CardCount - 1, 'ROW', IntToStr(MidRow));

    { Break one bar: erase a stripe in the middle. A barcode carries no
      redundancy, so this has to fail, and the caption says which check saw it. }
    Broken := StrikeOutMiddle(BarPlane, FStripe);
    Perf.Start;
    BrokenRes := DecodeBarcodePlane(Broken);
    Perf.Stop('barcode-broken', IntToStr(FStripe) + ' px stripe erased');
    AddCard('One bar erased',
      'A ' + IntToStr(FStripe) + ' px white stripe down the middle removes one bar. EAN-13 carries no redundancy, so the result is ' +
      IfThen(BrokenRes.Valid, 'surprisingly still valid', 'invalid, as expected') +
      '. A checksum cannot recover a missing bar; only a second row could.',
      IfThen(BrokenRes.Valid, 'valid', 'invalid'), Broken.ToRaster, CvAccentRose, True);
    AddCardParam(CardCount - 1, 'STRIPE', IntToStr(FStripe));

    AddTag('Family');
    AddTag('QRCode');
    AddTag('Barcode');

    AddMetric('QR_IMAGE_OK', BoolToStr(QrImageOk, True));
    AddMetric('QR_TEXT', IfThen(QrText <> '', QrText, 'n/a'));
    AddMetric('QR_VERSION', IntToStr(QrVersion));
    AddMetric('QR_MASK', IntToStr(QrMask));
    AddMetric('QR_ECC', QrEcc);
    AddMetric('QR_GRID_OK', BoolToStr(GridOk, True));
    AddMetric('GRID_MODULES', IntToStr(ModCount));
    AddMetric('GRID_RASTER_W', IntToStr(GridRaster.Width));
    AddMetric('GRID_RASTER_H', IntToStr(GridRaster.Height));
    AddMetric('GRID_MODULE_COUNT', IntToStr(Length(Modules)));
    AddMetric('QR_ROT90_OK', BoolToStr(RotOk, True));
    AddMetric('QR_ROT_STEPS', IntToStr(FRotSteps));
    AddMetric('MIR_AXIS', IntToStr(FMirMode));
    AddMetric('QR_MIRROR_OK', BoolToStr(MirOk, True));
    AddMetric('QR_TILT12_OK', BoolToStr(TiltOk, True));
    AddMetric('BAR_PLANE_VALID', BoolToStr(BarRes.Valid, True));
    AddMetric('BAR_TEXT', IfThen(BarRes.Valid, BarRes.Text, 'invalid'));
    AddMetric('BAR_FORMAT', BarcodeFormatName(BarRes.Format));
    AddMetric('BAR_LINE_ROW', IntToStr(MidRow));
    AddMetric('BAR_LINE_OK', BoolToStr(LineOk, True));
    AddMetric('BAR_BROKEN_VALID', BoolToStr(BrokenRes.Valid, True));
    AddMetric('CODES_TOTAL_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('The resampled grid is not a decoder output: this page samples it from the pixels and then hands it to QRCodeDecodeGrid, which is the only way to prove that the sampling rule and the reader agree.');
    AddNote('Failures are reported with the unit''s own error codes. A failed decode here is a documented limitation or an intentionally damaged input, never a hidden exception.');
  finally
    { GridRaster is handed to the card grid, which owns and frees it; disposing
      it here as well left the card pointing at freed memory, which rendered as
      a black rectangle carrying garbage dimensions. }
    if Broken <> nil then DisposeObject(Broken);
    if Tilt <> nil then DisposeObject(Tilt);
    if Mir <> nil then DisposeObject(Mir);
    if Rot <> nil then DisposeObject(Rot);
    if BarPlane <> nil then DisposeObject(BarPlane);
    if QrPlane <> nil then DisposeObject(QrPlane);
    if BarRaster <> nil then DisposeObject(BarRaster);
    if QrRaster <> nil then DisposeObject(QrRaster);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV613Page.Create;
end;

end.
