unit Z.Industry.Surface;

{
  A batch of small surface patches, and one threshold that cannot cover them.

  This unit works on images, not on numbers: twenty-four 64x64 patches of
  coated sheet, each either clean or carrying one of four defect families -
  which reduce to three reasons, and that reduction is the whole point:

    * a scratch: thin, sharp, high residual, small mass  - reason: sharp;
    * a spot: round, sharp, high residual, small mass     - reason: sharp;
    * a stain: broad, soft, low residual, large mass      - reason: diffuse;
    * a chipped edge: sharp, but its mass sits on the frame - reason: edge.

  Two ways to judge them, both cheap, both wrong in a different way:

    * one absolute threshold on the patch contrast - what a simple station
      does, and what a previous batch was calibrated to.  Contrast follows the
      texture, so a batch with a coarser texture lands above the threshold and
      good parts are scrapped; a broad shallow stain barely moves the contrast
      and is passed.  It fails in both directions at once, and the failure is
      not in the threshold, it is in the single number.
    * shape first, then each family on its own feature: look for mass (pixels
      that differ from a reference patch by more than the texture band), then
      say whether the mass is on the frame, whether it is broad and shallow,
      or whether it is sharp.  Mass cancels the texture, so it does not drift
      with a batch, and each family is gated where its own evidence lives.

  Processing reuses Z.Industry.Inspect (texture, injection, blur, residual
  peak, contrast); this unit adds the batch, the reference, the shape rule and
  the account.  All comments in English; the demo is allowed to speak Chinese.
}

{$DEFINE FPC_DELPHI_MODE}

{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Industry.Inspect;

type
  TPvKind = (pvClean, pvScratch, pvSpot, pvStain, pvChip);
  TPvShape = (psNone, psSharp, psDiffuse, psEdge);
  TPvPlan = (ppManual, ppGlobal, ppTyped);

  TPvFeature = record
    { peak |blur(patch) - blur(reference)| - the sharp evidence }
    Residual: Double;
    { standard deviation of the raw patch - the naive single number }
    Contrast: Double;
    { pixels that differ from the reference by more than the texture band }
    Mass: Double;
    { the part of that mass sitting on the frame band }
    EdgeMass: Double;
    EdgeShare: Double;
  end;

  TPvVerdict = record
    Feature: TPvFeature;
    Shape: TPvShape;
    DefectGlobal: Boolean;
    DefectTyped: Boolean;
  end;

  TPvPatch = record
    Kind: TPvKind;
    Seed: Cardinal;
    { from the coarser batch: texture moves, the part does not }
    Coarse: Boolean;
    Img: TInImage;
    Verdict: TPvVerdict;
  end;

  TPvBatch = array[0..23] of TPvPatch;

  TPvAccount = record
    Flagged: Integer;
    WrongScrap: Integer;
    Escaped: Integer;
    ReviewCost: Double;
    ScrapCost: Double;
    EscapeCost: Double;
    Total: Double;
  end;

const
  PvSize = 64;
  PvBase = 0.55;
  { the reference carries the texture of the batch it was cut from }
  PvRefAmplitude = 0.06;
  PvTexturePeriod = 3.0;
  PvCoarseAmplitude = 0.10;
  { deviation that still counts as texture, not as a defect }
  PvBand = 0.075;
  { the single number a previous batch was calibrated to }
  PvGlobalContrast = 0.05;
  { a sharp family needs this much residual and at least this much mass }
  PvSharpResidual = 0.16;
  PvMinMass = 12.0;
  { a diffuse family is broad and shallow: this much mass, no residual to
    speak of - the gate is the mass of a stain this size, measured on this
    batch, not a round number }
  PvDiffuseMass = 90.0;
  PvDiffuseResidual = 0.16;
  { edge damage: its mass sits on the frame }
  PvEdgeBand = 2;
  PvEdgeMass = 8.0;
  PvEdgeShare = 0.50;

  { money, per patch, in the unit the line actually argues in }
  PvReviewCost = 3.2;
  PvScrapCost = 12.0;
  PvEscapeCost = 45.0;

function PvKindName(const Kind: TPvKind): string;
function PvShapeName(const Shape: TPvShape): string;
function PvPlanName(const Plan: TPvPlan): string;
function PvIsDefectKind(const Kind: TPvKind): Boolean;
function PvDefectCount(const Batch: TPvBatch): Integer;

{ --- images ------------------------------------------------------------- }

function PvMakePatch(const Kind: TPvKind; const Seed: Cardinal;
  const Amplitude: Double): TInImage;
function PvMakeReference: TInImage;
function PvMassImage(const Img, RefImg: TInImage; const Band: Double): TInImage;

function PvFeatures(const Img, RefImg: TInImage; const Band: Double): TPvFeature;
function PvShapeOf(const Feature: TPvFeature): TPvShape;
function PvJudge(const Img, RefImg: TInImage): TPvVerdict;

{ the one place the batch composition lives, so the demo and the self test
  can never disagree about what the data is }
procedure PvBuildBatch(var Batch: TPvBatch; out RefImg: TInImage);

{ --- the account -------------------------------------------------------- }

function PvAccount(const Batch: TPvBatch; const Plan: TPvPlan): TPvAccount;

implementation

function PvKindName(const Kind: TPvKind): string;
begin
  case Kind of
    pvClean: Result := 'clean';
    pvScratch: Result := 'scratch';
    pvSpot: Result := 'spot';
    pvStain: Result := 'stain';
    pvChip: Result := 'chip';
  else
    Result := '?';
  end;
end;

function PvShapeName(const Shape: TPvShape): string;
begin
  case Shape of
    psNone: Result := 'none';
    psSharp: Result := 'sharp';
    psDiffuse: Result := 'diffuse';
    psEdge: Result := 'edge';
  else
    Result := '?';
  end;
end;

function PvPlanName(const Plan: TPvPlan): string;
begin
  case Plan of
    ppManual: Result := 'manual';
    ppGlobal: Result := 'single';
    ppTyped: Result := 'shaped';
  else
    Result := '?';
  end;
end;

function PvIsDefectKind(const Kind: TPvKind): Boolean;
begin
  Result := Kind <> pvClean;
end;

function PvDefectCount(const Batch: TPvBatch): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := Low(Batch) to High(Batch) do
    if PvIsDefectKind(Batch[I].Kind) then
      Inc(Result);
end;

function PvMakePatch(const Kind: TPvKind; const Seed: Cardinal;
  const Amplitude: Double): TInImage;
begin
  Result := InImageMake(PvSize, PvSize);
  if not InImageValid(Result) then
    Exit;

  { a short period keeps the texture gradient inside the reach of an absolute
    threshold; a long period would put every clean patch far below it and the
    single number would look better than it is }
  InMakeTexture(Result, Seed, PvTexturePeriod, Amplitude);

  case Kind of
    pvClean:
      ;
    pvScratch:
      InAddScratch(Result, 12, 46, 50, 16, 0.28);
    pvSpot:
      { a positive delta darkens: the contract subtracts it }
      InAddStain(Result, 30, 34, 5, 0.22);
    pvStain:
      InAddStain(Result, 34, 30, 12, 0.10);
    pvChip:
      { two pixels in from the frame: still on the band, and visible }
      InAddScratch(Result, 62, 8, 62, 56, 0.34);
  end;
end;

function PvMakeReference: TInImage;
begin
  Result := PvMakePatch(pvClean, 5, PvRefAmplitude);
end;

function PvMassImage(const Img, RefImg: TInImage; const Band: Double): TInImage;
var
  X, Y: Integer;
begin
  Result := InImageMake(Img.Width, Img.Height);
  if not (InImageValid(Img) and InImageValid(Result)
    and InImageValid(RefImg)) then
    Exit;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Abs(Img.Data[Y * Img.Width + X] - RefImg.Data[Y * Img.Width + X])
        > Band then
        Result.Data[Y * Img.Width + X] := 1.0
      else
        Result.Data[Y * Img.Width + X] := 0.0;
end;

function PvFeatures(const Img, RefImg: TInImage; const Band: Double)
  : TPvFeature;
var
  X, Y, Band0, Band1: Integer;
  D, Mean, Std: Double;
begin
  Result := Default(TPvFeature);
  if not (InImageValid(Img) and InImageValid(RefImg)) then
    Exit;

  Result.Residual := InResidualPeak(Img, RefImg);
  if not InMeanStd(Img, Mean, Std) then
    Std := 0;
  Result.Contrast := Std;

  Band0 := PvEdgeBand;
  Band1 := PvEdgeBand;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      begin
        D := Abs(Img.Data[Y * Img.Width + X] - RefImg.Data[Y * Img.Width + X]);
        if D > Band then
          begin
            Result.Mass := Result.Mass + 1;
            if (X < Band0) or (X >= Img.Width - Band1) or (Y < Band0)
              or (Y >= Img.Height - Band1) then
              Result.EdgeMass := Result.EdgeMass + 1;
          end;
      end;
  if Result.Mass > 0 then
    Result.EdgeShare := Result.EdgeMass / Result.Mass;
end;

function PvShapeOf(const Feature: TPvFeature): TPvShape;
begin
  { nothing but texture: no mass at all, so no threshold is consulted }
  if Feature.Mass < PvMinMass then
    Exit(psNone);
  { edge damage first: its mass sits on the frame, whatever its depth }
  if (Feature.EdgeMass >= PvEdgeMass) and (Feature.EdgeShare >= PvEdgeShare)
  then
    Exit(psEdge);
  { broad and shallow: mass without a residual to speak of }
  if (Feature.Mass >= PvDiffuseMass)
    and (Feature.Residual < PvDiffuseResidual) then
    Exit(psDiffuse);
  if Feature.Residual >= PvSharpResidual then
    Exit(psSharp);
  Result := psNone;
end;

function PvJudge(const Img, RefImg: TInImage): TPvVerdict;
begin
  Result := Default(TPvVerdict);
  Result.Feature := PvFeatures(Img, RefImg, PvBand);
  Result.Shape := PvShapeOf(Result.Feature);
  Result.DefectGlobal := Result.Feature.Contrast >= PvGlobalContrast;
  Result.DefectTyped := Result.Shape <> psNone;
end;

procedure PvBuildBatch(var Batch: TPvBatch; out RefImg: TInImage);
var
  Idx: Integer;

  procedure Put(const Kind: TPvKind; const Seed: Cardinal;
    const Coarse: Boolean);
  var
    Amp: Double;
  begin
    Batch[Idx].Kind := Kind;
    Batch[Idx].Seed := Seed;
    Batch[Idx].Coarse := Coarse;
    if Coarse then
      Amp := PvCoarseAmplitude
    else
      Amp := PvRefAmplitude;
    Batch[Idx].Img := PvMakePatch(Kind, Seed, Amp);
    Batch[Idx].Verdict := PvJudge(Batch[Idx].Img, RefImg);
    Inc(Idx);
  end;

var
  K: Integer;

begin
  RefImg := PvMakeReference;
  Idx := 0;
  { ten good patches of the calibrated batch }
  for K := 0 to 9 do
    Put(pvClean, 11 + K * 7, False);
  { two good patches from a batch whose texture is coarser: nothing is wrong
    with the part, only with the level }
  for K := 0 to 1 do
    Put(pvClean, 101 + K * 13, True);
  for K := 0 to 3 do
    Put(pvScratch, 21 + K * 7, False);
  for K := 0 to 2 do
    Put(pvSpot, 31 + K * 7, False);
  for K := 0 to 2 do
    Put(pvStain, 41 + K * 7, False);
  for K := 0 to 1 do
    Put(pvChip, 51 + K * 7, False);
end;

function PvAccount(const Batch: TPvBatch; const Plan: TPvPlan): TPvAccount;
var
  I: Integer;
  Flag: Boolean;
begin
  Result := Default(TPvAccount);
  for I := Low(Batch) to High(Batch) do
    begin
      case Plan of
        ppManual: Flag := True; { every patch is looked at by a person }
        ppGlobal: Flag := Batch[I].Verdict.DefectGlobal;
        ppTyped: Flag := Batch[I].Verdict.DefectTyped;
      else
        Flag := False;
      end;

      if Flag then
        Inc(Result.Flagged);

      { manual review decides nothing, so it can neither scrap a good part
        nor let a bad one through carried on money of a wrong verdict }
      if Plan <> ppManual then
        begin
          if PvIsDefectKind(Batch[I].Kind) and (not Flag) then
            Inc(Result.Escaped);
          if (not PvIsDefectKind(Batch[I].Kind)) and Flag then
            Inc(Result.WrongScrap);
        end;
    end;
  Result.ReviewCost := Result.Flagged * PvReviewCost;
  Result.ScrapCost := Result.WrongScrap * PvScrapCost;
  Result.EscapeCost := Result.Escaped * PvEscapeCost;
  Result.Total := Result.ReviewCost + Result.ScrapCost + Result.EscapeCost;
end;

end.
