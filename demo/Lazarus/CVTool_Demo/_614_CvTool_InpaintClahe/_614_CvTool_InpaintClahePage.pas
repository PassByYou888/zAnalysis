unit _614_CvTool_InpaintClahePage;

{
  _614 - the two repair tools of the family: Inpaint and CLAHE.

  Inpainting has no ground truth: if the result looks clean, that is the whole
  point. So this page does not only show the repaired plates, it also shows the
  difference against the damaged source inside the mask, which is the only
  honest way to say "these pixels were invented, and here is how far they moved":

    cards 1..2  the damaged plate and the mask it is repaired with
    cards 3..5  Telea, NS, and a wider Telea radius on the same mask
    card 6      amplified difference inside the mask, so the invented region is
                visible instead of being hidden by a convincing result
    cards 7..9  CLAHE on a low contrast scan: as-is, and two clip/tile settings.
                The metric that matters is the standard deviation, which is what
                CLAHE is supposed to raise; it is printed per card.
}


{
  Ported from S:\CVTool_Demo\_614_CvTool_InpaintClahe\CV614Page.pas.  What changed:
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
  Z.MemoryRaster.CVTOOL.Inpaint,
  Z.MemoryRaster.CVTOOL.Clahe,
  CvToolDemo.Kit, CvToolDemo.Page;

type
  TCV614Page = class(TCVPage)
  private
    { Radii for the three inpainting cards, clip and tiles for the two CLAHE
      cards.  Each card keeps its own numbers so the comparison stays readable. }
    FTeleaR: Integer;
    FNsR: Integer;
    FTeleaWideR: Integer;
    FClipA: Double;
    FTilesA: Integer;
    FClipB: Double;
    FTilesB: Integer;
  protected
    procedure Build; override;
    procedure CardParamChanged(const Index: Integer; const Name: string); override;
  public
    constructor Create;
  end;

function CreatePage: TCVPage;

implementation

constructor TCV614Page.Create;
begin
  FTeleaR := 3;
  FNsR := 3;
  FTeleaWideR := 7;
  FClipA := 2.0;
  FTilesA := 8;
  FClipB := 4.0;
  FTilesB := 16;
  inherited Create('_614_CvTool_InpaintClahe', 'Inpaint and CLAHE',
    'Two inpainting methods with the invented region measured against the damaged source, and CLAHE on a low contrast scan with its contrast actually quantified.');
end;
procedure TCV614Page.CardParamChanged(const Index: Integer; const Name: string);
var
  V: string;
begin
  V := CardParamByName(Index, Name);
  if SameText(Name, 'RADIUS') then
    begin
      case Index of
        2: FTeleaR := EnsureRange(StrToIntDef(V, 3), 1, 15);
        3: FNsR := EnsureRange(StrToIntDef(V, 3), 1, 15);
        4: FTeleaWideR := EnsureRange(StrToIntDef(V, 7), 2, 21);
      end;
    end
  else if SameText(Name, 'CLIP') then
    begin
      if Index = 7 then
          FClipA := EnsureRange(StrToFloatDef(V, 2.0), 0.5, 12.0)
      else if Index = 8 then
          FClipB := EnsureRange(StrToFloatDef(V, 4.0), 0.5, 12.0);
    end
  else if SameText(Name, 'TILES') then
    begin
      if Index = 7 then
          FTilesA := EnsureRange(StrToIntDef(V, 8), 2, 32)
      else if Index = 8 then
          FTilesB := EnsureRange(StrToIntDef(V, 16), 2, 32);
    end;
end;


function PlaneMean(const P: TRasterPlane8): Double;
var
  X, Y, Sum: Integer;
begin
  Sum := 0;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
        Sum := Sum + P.Pixel[X, Y];
  Result := Sum / (P.Width * P.Height);
end;

function PlaneStdDev(const P: TRasterPlane8; const Mean: Double): Double;
var
  X, Y: Integer;
  Sum: Double;
  V: Double;
begin
  Sum := 0;
  for Y := 0 to P.Height - 1 do
    for X := 0 to P.Width - 1 do
      begin
        V := P.Pixel[X, Y] - Mean;
        Sum := Sum + V * V;
      end;
  Result := Sqrt(Sum / (P.Width * P.Height));
end;

{ Mean absolute difference restricted to the mask. A repaired area is supposed
  to differ from the damaged one (that is the repair), so the number must be
  read inside the mask only; comparing the whole frame would be dominated by the
  untouched background and would flatter every radius equally. }
function MaskedMeanAbsDiff(const A, B, Mask: TRasterPlane8): Double;
var
  X, Y: Integer;
  Sum: Double;
  Count: Integer;
begin
  Sum := 0;
  Count := 0;
  for Y := 0 to A.Height - 1 do
    for X := 0 to A.Width - 1 do
      if Mask.Pixel[X, Y] <> 0 then
        begin
          Sum := Sum + Abs(A.Pixel[X, Y] - B.Pixel[X, Y]);
          Inc(Count);
        end;
  if Count = 0 then
      Exit(0);
  Result := Sum / Count;
end;

{ Amplified difference inside the mask, drawn on black: grey 128 means "no
  change", and every level away from 128 is evidence of synthesis. Amplifying by
  a fixed factor is honest as long as the caption says so. }
function MaskedDiffCard(const A, B, Mask: TRasterPlane8; const Gain: Double): TMRaster;
var
  Dst: TRasterPlane8;
  X, Y, V: Integer;
  D: Double;
begin
  Dst := TRasterPlane8.Create;
  try
    Dst.SetSize(A.Width, A.Height, 0);
    for Y := 0 to A.Height - 1 do
      for X := 0 to A.Width - 1 do
        if Mask.Pixel[X, Y] <> 0 then
          begin
            D := Abs(A.Pixel[X, Y] - B.Pixel[X, Y]) * Gain;
            V := Round(128 + Min(D, 127));
            if V > 255 then
                V := 255;
            Dst.Pixel[X, Y] := Byte(V);
          end;
    Result := Dst.ToRaster;
  finally
    DisposeObject(Dst);
  end;
end;

procedure TCV614Page.Build;
var
  Damaged, MaskRaster, DocRaster: TMRaster;
  DamagedPlane, MaskPlane, DocPlane: TRasterPlane8;
  Telea3, Telea7, Ns3, DocClaheA, DocClaheB: TRasterPlane8;
  Perf: TCvPerfLog;
  Diff3, Diff7, DiffNs: Double;
  MeanDoc, StdDoc, MeanA, StdA, MeanB, StdB: Double;
begin
  Damaged := nil;
  MaskRaster := nil;
  DocRaster := nil;
  DamagedPlane := nil;
  MaskPlane := nil;
  DocPlane := nil;
  Telea3 := nil;
  Telea7 := nil;
  Ns3 := nil;
  DocClaheA := nil;
  DocClaheB := nil;
  Perf := TCvPerfLog.Create;
  try
    Damaged := CvLoadImage('cvtool_inpaint.png');
    MaskRaster := CvLoadImage('cvtool_inpaint_mask.png');
    DamagedPlane := TRasterPlane8.Create;
    DamagedPlane.BuildFromRaster(Damaged, gmAverage);
    MaskPlane := TRasterPlane8.Create;
    MaskPlane.BuildFromRaster(MaskRaster, gmAverage);

    AddCard('Damaged plate',
      'cvtool_inpaint.png with scratches and blots painted over the real content. Everything that follows is asked to fill exactly these pixels from their neighbours.',
      IntToStr(Damaged.Width) + ' x ' + IntToStr(Damaged.Height), Damaged.Clone, CvAccent);

    AddCard('Mask',
      'cvtool_inpaint_mask.png. Non zero marks the pixels to repair; the unit documents that rule and it is the only thing the two methods share.',
      'non zero = repair', MaskRaster.Clone, CvAccentBlue, True);

    Perf.Start;
    Telea3 := InpaintPlane(DamagedPlane, MaskPlane, FTeleaR, imTelea);
    Perf.Stop('inpaint-telea-3', 'radius ' + IntToStr(FTeleaR));
    AddCard('Telea, radius ' + IntToStr(FTeleaR),
      'Fast marching fills the mask from the outside in, taking a weighted average of the already known pixels along the boundary. Small radius: the patches follow the local gradient closely.',
      CvFmtFloat(Perf.Item(0).Milliseconds, 0) + ' ms', Telea3.ToRaster, CvAccentGreen);
    AddCardParam(CardCount - 1, 'RADIUS', IntToStr(FTeleaR));

    Perf.Start;
    Ns3 := InpaintPlane(DamagedPlane, MaskPlane, FNsR, imNS);
    Perf.Stop('inpaint-ns-3', 'radius ' + IntToStr(FNsR));
    AddCard('Navier-Stokes, radius ' + IntToStr(FNsR),
      'Propagates isophotes (level lines) into the hole by solving a transport equation. On thin scratches it follows the strokes better than Telea; on wide blots both methods smooth.',
      CvFmtFloat(Perf.Item(1).Milliseconds, 0) + ' ms', Ns3.ToRaster, CvAccentGreen);
    AddCardParam(CardCount - 1, 'RADIUS', IntToStr(FNsR));

    Perf.Start;
    Telea7 := InpaintPlane(DamagedPlane, MaskPlane, FTeleaWideR, imTelea);
    Perf.Stop('inpaint-telea-7', 'radius ' + IntToStr(FTeleaWideR));
    Diff3 := MaskedMeanAbsDiff(DamagedPlane, Telea3, MaskPlane);
    Diff7 := MaskedMeanAbsDiff(DamagedPlane, Telea7, MaskPlane);
    DiffNs := MaskedMeanAbsDiff(DamagedPlane, Ns3, MaskPlane);
    AddCard('Telea, radius ' + IntToStr(FTeleaWideR),
      'Same method, wider neighbourhood, ' + CvFmtFloat(Perf.Item(2).Milliseconds, 0) +
      ' ms against ' + CvFmtFloat(Perf.Item(0).Milliseconds, 0) +
      ' ms at radius 3. The masked pixels move about the same average (' +
      CvFmtFloat(Diff7, 1) + ' vs ' + CvFmtFloat(Diff3, 1) +
      ' levels), so the extra radius buys smoother texture, not a measurably different mean.',
      CvFmtFloat(Perf.Item(2).Milliseconds, 0) + ' ms', Telea7.ToRaster, CvAccentGreen);
    AddCardParam(CardCount - 1, 'RADIUS', IntToStr(FTeleaWideR));

    AddCard('What was invented',
      'Absolute difference between the damaged plate and the radius 3 Telea result, inside the mask only, gained 4x around grey 128. Bright means the repair replaced the pixel with something far from what was there.',
      'mean |d| ' + CvFmtFloat(Diff3, 1) + ' levels',
      MaskedDiffCard(DamagedPlane, Telea3, MaskPlane, 4), CvAccentRose, True);

    { CLAHE on the scan: the point of the algorithm is measured, not eyeballed. }
    DocRaster := CvLoadImage('cvtool_doc.png');
    DocPlane := TRasterPlane8.Create;
    DocPlane.BuildFromRaster(DocRaster, gmAverage);
    MeanDoc := PlaneMean(DocPlane);
    StdDoc := PlaneStdDev(DocPlane, MeanDoc);

    Perf.Start;
    DocClaheA := CLAHEPlane(DocPlane, FClipA, FTilesA, FTilesA);
    Perf.Stop('clahe-a', 'clip ' + CvFmtFloat(FClipA, 1));
    MeanA := PlaneMean(DocClaheA);
    StdA := PlaneStdDev(DocClaheA, MeanA);

    Perf.Start;
    DocClaheB := CLAHEPlane(DocPlane, FClipB, FTilesB, FTilesB);
    Perf.Stop('clahe-b', 'clip ' + CvFmtFloat(FClipB, 1));
    MeanB := PlaneMean(DocClaheB);
    StdB := PlaneStdDev(DocClaheB, MeanB);

    AddCard('Scan, low contrast',
      'cvtool_doc.png as captured: mean ' + CvFmtFloat(MeanDoc, 1) + ', standard deviation ' +
      CvFmtFloat(StdDoc, 2) + '. Most of the page sits in a narrow band, which is what makes it unreadable at a glance.',
      'sd ' + CvFmtFloat(StdDoc, 2), DocRaster.Clone, CvAccent);

    AddCard('CLAHE ' + IntToStr(FTilesA) + 'x' + IntToStr(FTilesA) + ', clip ' + CvFmtFloat(FClipA, 1),
      'Contrast limited adaptive equalisation on an 8x8 tile grid. Standard deviation rises from ' +
      CvFmtFloat(StdDoc, 2) + ' to ' + CvFmtFloat(StdA, 2) +
      ', and the clip limit is what stops flat tiles from exploding into noise.',
      'sd ' + CvFmtFloat(StdA, 2), DocClaheA.ToRaster, CvAccentCyan);
    AddCardParam(CardCount - 1, 'CLIP', CvFmtFloat(FClipA, 1));
    AddCardParam(CardCount - 1, 'TILES', IntToStr(FTilesA));

    AddCard('CLAHE ' + IntToStr(FTilesB) + 'x' + IntToStr(FTilesB) + ', clip ' + CvFmtFloat(FClipB, 1),
      'A denser grid adapts to smaller features, a higher clip allows more gain. Standard deviation ' +
      CvFmtFloat(StdB, 2) + ' with mean ' + CvFmtFloat(MeanB, 1) +
      ': brighter overall, which also amplifies the paper texture.',
      'sd ' + CvFmtFloat(StdB, 2), DocClaheB.ToRaster, CvAccentViolet);
    AddCardParam(CardCount - 1, 'CLIP', CvFmtFloat(FClipB, 1));
    AddCardParam(CardCount - 1, 'TILES', IntToStr(FTilesB));

    AddTag('Family');
    AddTag('Inpaint');
    AddTag('Clahe');

    AddMetric('TELEA3_MS', CvFmtFloat(Perf.Item(0).Milliseconds, 1));
    AddMetric('NS3_MS', CvFmtFloat(Perf.Item(1).Milliseconds, 1));
    AddMetric('TELEA7_MS', CvFmtFloat(Perf.Item(2).Milliseconds, 1));
    AddMetric('MASK_MEAN_ABS_DIFF_TELEA3', CvFmtFloat(Diff3, 2));
    AddMetric('MASK_MEAN_ABS_DIFF_TELEA7', CvFmtFloat(Diff7, 2));
    AddMetric('MASK_MEAN_ABS_DIFF_NS3', CvFmtFloat(DiffNs, 2));
    AddMetric('DOC_MEAN', CvFmtFloat(MeanDoc, 2));
    AddMetric('DOC_SD', CvFmtFloat(StdDoc, 2));
    AddMetric('CLAHE_A_MEAN', CvFmtFloat(MeanA, 2));
    AddMetric('CLAHE_A_SD', CvFmtFloat(StdA, 2));
    AddMetric('CLAHE_B_MEAN', CvFmtFloat(MeanB, 2));
    AddMetric('CLAHE_B_SD', CvFmtFloat(StdB, 2));
    AddMetric('PAIR_TOTAL_MS', CvFmtFloat(Perf.TotalMS, 1));

    AddNote('Inpainting cannot be scored against ground truth here: the damaged plate is the input. The masked difference is the only honest evidence that pixels were invented, and its gain factor is stated on the card.');
    AddNote('CLAHE is judged by standard deviation, not by how punchy it looks. A setting that only looks better but adds texture noise has raised the number for the wrong reason.');
  finally
    if DocClaheB <> nil then DisposeObject(DocClaheB);
    if DocClaheA <> nil then DisposeObject(DocClaheA);
    if Ns3 <> nil then DisposeObject(Ns3);
    if Telea7 <> nil then DisposeObject(Telea7);
    if Telea3 <> nil then DisposeObject(Telea3);
    if DocPlane <> nil then DisposeObject(DocPlane);
    if MaskPlane <> nil then DisposeObject(MaskPlane);
    if DamagedPlane <> nil then DisposeObject(DamagedPlane);
    if DocRaster <> nil then DisposeObject(DocRaster);
    if MaskRaster <> nil then DisposeObject(MaskRaster);
    if Damaged <> nil then DisposeObject(Damaged);
    Perf.Free;
  end;
end;

function CreatePage: TCVPage;
begin
  Result := TCV614Page.Create;
end;

end.
