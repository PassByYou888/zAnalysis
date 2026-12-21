unit _298_VisionGaugeScene;

{
  Demo _298 - machine-vision gauge.  FPC/LCL port of
  S:\Industry_Demo\_298_Industry_VisionGauge\_298_VisionGaugeScene.pas.

  One synthetic frame, two measurements that a real inspection cell performs on
  the same image:

    1. a subpixel edge pair across the part, converted to millimetres with a
       caller-supplied 0.05 mm/pixel calibration;
    2. bright pad segmentation (area, centroid, fill ratio, elongation), the
       feature set a defect classifier would consume next.

  The frame is generated deterministically (31-bit LCG noise) so two runs of the
  demo are byte-comparable, which is what makes the acceptance numbers below
  meaningful.

  Ownership note: Z.Industry.VisionMeasure.VisionPlaneFromRaster returns a newly
  allocated TRasterPlane8; the caller owns it.  This scene frees it in Destroy,
  because a per-frame leak in an inspection loop is invisible until the line has
  been running for a shift.

  Port notes against the Delphi build:
    * System.* namespaced units do not exist in FPC, so the uses clause names
      plain SysUtils / Classes / Math / StrUtils;
    * a record field cannot be read straight off a function result in FPC, so
      the flat-row rejection test stores the edge in a local first.
}

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Math, StrUtils,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  Z.MemoryRaster.CVTOOL.Base, Z.MemoryRaster.CVTOOL.ConnectedComponents,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Industry.VisionMeasure;

type
  TVisionGaugeScene = class
  private
    FSeed: Int64;
    FSrc: TMRaster;
    FPlane: TRasterPlane8;
    FLeft, FRight: TIndEdge;
    FBlobs: TIndBlobArray;
    FPartMean: Double;
    FGaugeMM: Double;
    FChecks: TDemoChecks;
    FTraceFile: string;
    procedure ST(const Stage: string);
    function NextUniform: Double;
    function NextNoise: Double;
    procedure BuildFrame;
    procedure Measure;
    procedure RunChecks;
    procedure DrawProfile(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    function GetBlobCount: Integer;
    function GetBlobArea(const AIndex: Integer): Integer;
    function GetBlobCentroidX(const AIndex: Integer): Double;
    function GetBlobCentroidY(const AIndex: Integer): Double;
    function GetBlobFill(const AIndex: Integer): Double;
    function GetBlobElongation(const AIndex: Integer): Double;
    function GetMinFill: Double;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    { The inspection frame plus its overlays, laid out inside the rectangle the
      paint box reports.  The profile strip has its own entry point because it
      lives in a different control on the window. }
    procedure DrawFrame(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawProfileStrip(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure Resample(const ASeed: Int64);
    function Report: string;
    property GaugeMM: Double read FGaugeMM;
    property LeftStrength: Double read FLeft.Strength;
    property RightStrength: Double read FRight.Strength;
    property PartMean: Double read FPartMean;
    property BlobCount: Integer read GetBlobCount;
    property MinFill: Double read GetMinFill;
    property BlobArea[const AIndex: Integer]: Integer read GetBlobArea;
    property BlobCentroidX[const AIndex: Integer]: Double read GetBlobCentroidX;
    property BlobCentroidY[const AIndex: Integer]: Double read GetBlobCentroidY;
    property BlobFill[const AIndex: Integer]: Double read GetBlobFill;
    property BlobElongation[const AIndex: Integer]: Double read GetBlobElongation;
  end;

implementation

const
  FrameW = 400;
  FrameH = 300;
  { Part body, inclusive pixel coordinates, and the cavity that makes the
    fill-ratio check non-trivial on the second pad. }
  PartLeft = 60;
  PartRight = 339;
  PartTop = 70;
  PartBottom = 229;
  GreyBack = 60;
  GreyPart = 130;
  GreyPad = 240;
  { 0.05 mm per pixel: a 280 pixel body must read as 14.000 mm. }
  MMPerPixel = 0.05;

constructor TVisionGaugeScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  FSeed := 20261127;
  FChecks := TDemoChecks.Create;
  ST('vision.ctor');
end;

destructor TVisionGaugeScene.Destroy;
begin
  FPlane.Free;
  FSrc.Free;
  FChecks.Free;
  inherited Destroy;
end;

procedure TVisionGaugeScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
      TraceStage(FTraceFile, Stage);
end;

function TVisionGaugeScene.NextUniform: Double;
begin
  FSeed := (FSeed * 1103515245 + 12345) mod 2147483648;
  Result := FSeed / 2147483648.0;
end;

function TVisionGaugeScene.NextNoise: Double;
begin
  { +/-3 grey levels: enough to prove the subpixel estimator is not just picking
    the first threshold crossing, small enough to keep the truth value known. }
  Result := (NextUniform - 0.5) * 6.0;
end;

procedure TVisionGaugeScene.Prepare;
begin
  ST('vision.prepare.begin');
  BuildFrame;
  Measure;
  RunChecks;
  ST('vision.prepare.done');
end;

procedure TVisionGaugeScene.BuildFrame;
var
  X, Y: Integer;
  G: Byte;
  CX, CY, R: Integer;
  DX, DY: Integer;
begin
  FSrc := NewRaster();
  FSrc.SetSize(FrameW, FrameH);
  for Y := 0 to FrameH - 1 do
    for X := 0 to FrameW - 1 do
      begin
        G := GreyBack;
        if (X >= PartLeft) and (X <= PartRight) and
           (Y >= PartTop) and (Y <= PartBottom) then
            G := GreyPart;
        G := Byte(Max(0, Min(255, Round(G + NextNoise))));
        FSrc.Pixel[X, Y] := RColor(G, G, G);
      end;

  { Pad 1: solid 40x30 rectangle. }
  for Y := 100 to 129 do
    for X := 140 to 179 do
        FSrc.Pixel[X, Y] := RColor(GreyPad, GreyPad, GreyPad);

  { Pad 2: the same rectangle with a 10x10 bite out of the lower right corner,
    area 1100 instead of 1200, fill ratio 0.917. }
  for Y := 100 to 129 do
    for X := 210 to 249 do
      if not ((X >= 240) and (Y >= 120)) then
          FSrc.Pixel[X, Y] := RColor(GreyPad, GreyPad, GreyPad);

  { Pad 3: a disc, because a round pad must not report the same fill ratio as a
    rectangle; r = 14 gives roughly 615 pixels against a 28x28 box. }
  CX := 300;
  CY := 115;
  R := 14;
  for DY := -R to R do
    for DX := -R to R do
      if (DX * DX + DY * DY) <= R * R then
          FSrc.Pixel[CX + DX, CY + DY] := RColor(GreyPad, GreyPad, GreyPad);

  { A 8x8 dirt speck on the part: below the 100 pixel area gate, so it must not
    be reported as a pad. }
  for Y := 180 to 187 do
    for X := 150 to 157 do
        FSrc.Pixel[X, Y] := RColor(GreyBack, GreyBack, GreyBack);

  ST('vision.frame.built');
end;

procedure TVisionGaugeScene.Measure;
begin
  FPlane := VisionPlaneFromRaster(FSrc);
  ST('vision.plane.done ' + IntToStr(FPlane.Width) + 'x' + IntToStr(FPlane.Height));

  { Row 200 sits below every pad, so the two edges measured there belong to the
    part body only - the pads must not pollute a width measurement. }
  FLeft := VisionEdgeAlongRow(FPlane, 200, 40, 120, True);
  FRight := VisionEdgeAlongRow(FPlane, 200, 300, 380, False);
  ST('vision.edges.done');

  FPartMean := VisionMeanGrey(FPlane, 70, 200, 330, 220);
  FBlobs := VisionBlobs(FPlane, 180, 100, True);
  ST('vision.blobs.done count=' + IntToStr(Length(FBlobs)));

  FGaugeMM := VisionEdgeDistance(FLeft, FRight) * MMPerPixel;
end;

procedure TVisionGaugeScene.RunChecks;
var
  I, PadCount, Solid, Notched, Round1: Integer;
  DistancePx: Double;
  FlatEdge: TIndEdge;
begin
  FChecks.Check('edge-left-valid', FLeft.Valid,
    'strength=' + DemoNum(FLeft.Strength, 1));
  FChecks.Check('edge-right-valid', FRight.Valid,
    'strength=' + DemoNum(FRight.Strength, 1));

  DistancePx := VisionEdgeDistance(FLeft, FRight);
  { The body spans PartRight-PartLeft+1 = 280 pixels, so edge-to-edge distance
    must land within half a pixel of 280: any drift means the estimator or the
    pixel-centre convention changed. }
  FChecks.CheckClose('edge-distance-280px', DistancePx, 280.0, 0.6);
  FChecks.CheckClose('gauge-mm', FGaugeMM, DistancePx * MMPerPixel, 1E-12);
  FChecks.CheckClose('gauge-mm-vs-nominal', FGaugeMM, 14.0, 0.03);

  FChecks.CheckClose('part-mean-grey', FPartMean, GreyPart, 3.0);

  { Identify the pads by their known geometry rather than by index: raster
    order is stable, but naming the pad by area makes the check read as a
    measurement, not as an assumption about ordering. }
  PadCount := Length(FBlobs);
  Solid := -1;
  Notched := -1;
  Round1 := -1;
  for I := 0 to PadCount - 1 do
    begin
      if FBlobs[I].Area = 1200 then
          Solid := I;
      if FBlobs[I].Area = 1100 then
          Notched := I;
      if (FBlobs[I].Area >= 560) and (FBlobs[I].Area <= 670) then
          Round1 := I;
    end;

  FChecks.Check('blob-count-3', PadCount = 3,
    'found=' + IntToStr(PadCount) + ' (dirt must be filtered)');

  if Solid >= 0 then
    begin
      FChecks.CheckClose('blob-solid-fill', FBlobs[Solid].FillRatio, 1.0, 1E-9);
      FChecks.CheckClose('blob-solid-centroid-x', FBlobs[Solid].CentroidX, 159.5, 0.01);
      FChecks.Check('blob-solid-elongation',
        Abs(FBlobs[Solid].Elongation - 40 / 30) < 0.2,
        'elongation=' + DemoNum(FBlobs[Solid].Elongation, 3) + ' vs 1.333');
    end
  else
      FChecks.Check('blob-solid-found', False, 'no 1200 px pad');

  if Notched >= 0 then
      FChecks.CheckClose('blob-notched-fill', FBlobs[Notched].FillRatio,
        1100 / 1200, 1E-9)
  else
      FChecks.Check('blob-notched-found', False, 'no 1100 px pad');

  if Round1 >= 0 then
    begin
      { A disc must report elongation near 1: the second-moment ratio is what
        separates a round pad from a scratch. }
      FChecks.Check('blob-round-is-round',
        Abs(FBlobs[Round1].Elongation - 1.0) < 0.2,
        'elongation=' + DemoNum(FBlobs[Round1].Elongation, 3));
      FChecks.Check('blob-round-fill-below-rect',
        FBlobs[Round1].FillRatio < 0.85,
        'fill=' + DemoNum(FBlobs[Round1].FillRatio, 3));
    end
  else
      FChecks.Check('blob-round-found', False, 'no round pad');

  { A perfectly flat row carries no edge; returning a position there would be
    worse than returning nothing, because the caller would trust it. }
  FlatEdge := VisionEdgeAlongRow(FPlane, 250, 70, 330, True);
  FChecks.CheckRejected('flat-row-rejected', FlatEdge.Valid,
    'constant grey has no edge');

  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

function MapX(const SrcX, SrcW, DX, DW: Integer): Double;
begin
  Result := DX + DW * SrcX / SrcW;
end;

function MapY(const SrcY, SrcH, DY, DH: Integer): Double;
begin
  Result := DY + DH * SrcY / SrcH;
end;

procedure TVisionGaugeScene.DrawProfile(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, PX, Samples: Integer;
  Grey, BarH, BaseY, BarX: Double;
  Col: TRColor;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  { Title kept short: a longer caption ran past the panel edge and into the
    info panel on the right at this width. }
  Canvas.DrawText('边缘剖面 / 第 200 行', X + 14, Y + 10, 13, VDemoText);
  Canvas.DrawText('亚像素 x = ' + DemoNum(FLeft.Position, 3) + '（像素索引）',
    X + 14, Y + 28, 11, VDemoAmber);

  BaseY := Y + H - 34;
  Samples := 46;
  BarH := BaseY - (Y + 48);
  if BarH < 8 then
      BarH := 8;

  { Baseline first: without it the bars float and the grey scale is unreadable. }
  Canvas.LineF(X + 20, BaseY, X + W - 20, BaseY, VDemoGrid, False);
  { Grey reference level: a bar chart of 8-bit samples means nothing without a
    scale, and this part sits right at grey 130. }
  Grey := 128;
  Canvas.LineF(X + 20, BaseY - BarH * Grey / 255.0, X + W - 20,
    BaseY - BarH * Grey / 255.0, VDemoGrid, False);
  { Legend chip: the label sits on top of the bars, so it needs a background. }
  Canvas.FillRect(X + W - 54, Round(BaseY - BarH * Grey / 255.0) - 13,
    X + W - 14, Round(BaseY - BarH * Grey / 255.0) - 1, VDemoPanel);
  Canvas.DrawText('g=128', X + W - 50,
    Round(BaseY - BarH * Grey / 255.0) - 12, 9, VDemoMuted);
  Canvas.DrawText('x=42', X + 16, Y + H - 24, 10, VDemoMuted);
  Canvas.DrawText('x=87', X + W - 44, Y + H - 24, 10, VDemoMuted);

  for I := 0 to Samples - 1 do
    begin
      PX := 42 + I;
      if PX > FrameW - 1 then
          Break;
      Grey := FPlane.Pixel[PX, 200];
      Col := VDemoBlue;
      if PX >= Round(FLeft.Position) then
          Col := VDemoAmber;
      BarX := X + 20 + (W - 40) * I / (Samples - 1);
      Canvas.LineF(BarX, BaseY - 1, BarX, BaseY - 1 - BarH * Grey / 255.0,
        Col, False);
    end;
end;

procedure TVisionGaugeScene.DrawFrame(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I: Integer;
  DW, DH, DX, DY: Integer;
  EX, EY: Double;
begin
  Canvas.FillRect(X, Y, X + W, Y + H, VDemoPanel);
  Canvas.DrawText('合成图像 / 红色=实测边缘，绿色=焊盘质心',
    X + 10, Y + 8, 11, VDemoMuted);

  { The synthetic frame is 400x300, i.e. 4:3.  It is fitted, not stretched: a
    distorted gauge image would make the millimetre callout a lie. }
  DW := W - 24;
  DH := Round(DW * FrameH / FrameW);
  if DH > H - 40 then
    begin
      DH := H - 40;
      DW := Round(DH * FrameW / FrameH);
    end;
  DX := X + (W - DW) div 2;
  DY := Y + 30 + (H - 40 - DH) div 2;

  Canvas.DrawRaster(FSrc, MakeRectV2(0, 0, FrameW, FrameH),
    MakeRectV2(DX, DY, DX + DW, DY + DH), True);

  { Edge markers are full height on purpose: at 0.05 mm/px a 0.1 px error is
    already 5 um, so the picture and the number must agree at that scale. }
  Canvas.LineF(DX + DW * FLeft.Position / FrameW, DY,
    DX + DW * FLeft.Position / FrameW, DY + DH, VDemoRed, False);
  Canvas.LineF(DX + DW * FRight.Position / FrameW, DY,
    DX + DW * FRight.Position / FrameW, DY + DH, VDemoRed, False);

  { The measured row is drawn dashed: it ties the profile chart below to the
    picture above, and a solid line would be mistaken for another edge. }
  EY := DY + DH * 200 / FrameH;
  I := 0;
  while I < DW do
    begin
      Canvas.LineF(DX + I, EY, DX + Min(I + 9, DW), EY, VDemoAmber, False);
      Inc(I, 15);
    end;
  Canvas.DrawText('第 200 行', DX + 8, Round(EY) - 16, 10, VDemoAmber);

  for I := 0 to Length(FBlobs) - 1 do
    begin
      EX := DX + DW * FBlobs[I].CentroidX / FrameW;
      EY := DY + DH * FBlobs[I].CentroidY / FrameH;
      Canvas.DrawCircle(MakeVec2(EX, EY), 6, VDemoGreen);
      Canvas.LineF(EX - 9, EY, EX + 9, EY, VDemoGreen, False);
      Canvas.LineF(EX, EY - 9, EX, EY + 9, VDemoGreen, False);
    end;

  Canvas.DrawText(Format('%s mm ／ %d 个焊盘 ／ 最小填充率 %s',
    [DemoNum(FGaugeMM, 3), Length(FBlobs), DemoNum(GetMinFill, 3)]),
    X + 10, Y + H - 20, 11, VDemoAmber);
end;

procedure TVisionGaugeScene.DrawProfileStrip(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
begin
  DrawProfile(Canvas, X, Y, W, H);
end;

procedure TVisionGaugeScene.Resample(const ASeed: Int64);
begin
  FSeed := ASeed;
  Prepare;
end;

function TVisionGaugeScene.GetBlobCount: Integer;
begin
  Result := Length(FBlobs);
end;

function TVisionGaugeScene.GetBlobArea(const AIndex: Integer): Integer;
begin
  if (AIndex >= 0) and (AIndex < Length(FBlobs)) then
      Result := FBlobs[AIndex].Area
  else
      Result := 0;
end;

function TVisionGaugeScene.GetBlobCentroidX(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Length(FBlobs)) then
      Result := FBlobs[AIndex].CentroidX
  else
      Result := 0;
end;

function TVisionGaugeScene.GetBlobCentroidY(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Length(FBlobs)) then
      Result := FBlobs[AIndex].CentroidY
  else
      Result := 0;
end;

function TVisionGaugeScene.GetBlobFill(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Length(FBlobs)) then
      Result := FBlobs[AIndex].FillRatio
  else
      Result := 0;
end;

function TVisionGaugeScene.GetBlobElongation(const AIndex: Integer): Double;
begin
  if (AIndex >= 0) and (AIndex < Length(FBlobs)) then
      Result := FBlobs[AIndex].Elongation
  else
      Result := 0;
end;

function TVisionGaugeScene.GetMinFill: Double;
var
  I: Integer;
  M: Double;
begin
  M := 1.0;
  for I := 0 to Length(FBlobs) - 1 do
    if FBlobs[I].FillRatio < M then
        M := FBlobs[I].FillRatio;
  Result := M;
end;

function TVisionGaugeScene.Report: string;
begin
  Result := FChecks.Report;
end;

end.
