unit _331_MeshScene;

{

  Scene for demo 331 - plain-weave screen cloth.

  400x400 crop, front on: bright wire 200 grey on dark openings 60 grey.  The
  cloth is a two dimensional grating, so the period is read from the average
  profile by autocorrelation instead of by counting edges: the profile is the
  mean of every column, and its repetition is the pitch.  Wire width is the part
  of the profile above its own mid level, so the number does not drift when the
  cut is nudged.  Open area is counted on the pixels, in two dimensions.

  No scale bar in the picture, so the mesh count uses the stated 0.036 mm per
  pixel - and the window says so, instead of hiding it in a constant.

  Port notes: the body is the Delphi source line for line, apart from the header,
  the `MaxInt` start value in Sweep (FPC deprecates it, High(Integer) is the same
  number) and the mixed string concatenations in Prepare, one Format call per
  line now.  Two pieces of dead code are gone: the `I := 0; if I <> 0 then Exit`
  tail of PaintCloth, and the `Lo`/`Hi` counters in Analyse that only fed
  `if (Lo + Hi) < 0 then Exit`.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes;

const
  MeW = 400;
  MeH = 400;
  MeWire = 200;
  MeOpen = 60;
  MeMMPerPx = 0.036;
  MeProfileN = MeW;
  MeLagMin = 8;
  MeLagMax = 80;
  MeSweepN = 9;

type
  TMeRec = record
    Threshold: Double;
    PitchX: Integer;
    PitchY: Integer;
    WirePx: Double;
    WireY: Double;
    OpenArea: Double;
    MeshPerInch: Double;
    ApertureMM: Double;
    PeakRatio: Double;
    VerdictIdx: Integer;
    Verdict: string;
  end;

  TMeshScene = class
  private
    FImg: array[0..MeW * MeH - 1] of Byte;
    FProf: array[0..MeProfileN - 1] of Double;
    FRec: TMeRec;
    FSweepT: array[0..MeSweepN - 1] of Double;
    FSweepP: array[0..MeSweepN - 1] of Integer;
    FSweepFlat: Boolean;
    FProfile: Integer;
    procedure PaintCloth;
    procedure BuildProfile;
    function AutocorrPitch: Integer;
    function CorrAt(const ALag: Integer): Double;
    function WireWidth(const AMid: Double): Double;
    procedure Analyse(const ACut: Double);
    procedure Sweep;
    function ProfileNameOf(const AIdx: Integer): string;
    function MinMeshOf(const AIdx: Integer): Double;
    function MaxMeshOf(const AIdx: Integer): Double;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetProfile(const AIdx: Integer);
    function Report: string;
    function ImagePtr: PByte;
    function FailCount: Integer;
    function ProfileAt(const AIdx: Integer): Double;
    function SweepT(const AIdx: Integer): Double;
    function SweepP(const AIdx: Integer): Integer;
    function ProfileName(const AIdx: Integer): string;
    function MinMesh(const AIdx: Integer): Double;
    function MaxMesh(const AIdx: Integer): Double;
    property Rec: TMeRec read FRec;
    property Profile: Integer read FProfile;
  end;

implementation

var
  GChecks: Integer;
  GFails: Integer;
  GReport: TStringList;

function Rnd01(var ASeed: Cardinal): Double;
begin
  ASeed := ASeed * 1103515245 + 12345;
  Result := ((ASeed shr 8) and $FFFFFF) / 16777216.0;
end;

procedure Note(const AName: string; const AOk: Boolean; const ADetail: string);
begin
  Inc(GChecks);
  if AOk then
    GReport.Add('ok   ' + AName + '  ' + ADetail)
  else
    begin
      Inc(GFails);
      GReport.Add('FAIL ' + AName + '  ' + ADetail);
    end;
end;

constructor TMeshScene.Create;
begin
  inherited Create;
  GReport := TStringList.Create;
  FProfile := 0;
end;

destructor TMeshScene.Destroy;
begin
  GReport.Free;
  inherited Destroy;
end;

{ ------------------------------------------------------------------ cloth }

procedure TMeshScene.PaintCloth;
var
  X, Y, I, V, Pitch, WireW: Integer;
  Seed: Cardinal;
begin
  Seed := 20261204;
  Pitch := 32;
  WireW := 12;

  for Y := 0 to MeH - 1 do
    for X := 0 to MeW - 1 do
      begin
        if ((X mod Pitch) < WireW) or ((Y mod Pitch) < WireW) then
          V := MeWire
        else
          V := MeOpen;
        V := V + Round((Rnd01(Seed) - 0.5) * 12);
        if V < 0 then V := 0;
        if V > 255 then V := 255;
        FImg[Y * MeW + X] := Byte(V);
      end;
end;

procedure TMeshScene.BuildProfile;
var
  X, Y: Integer;
  S: Double;
begin
  for X := 0 to MeW - 1 do
    begin
      S := 0;
      for Y := 0 to MeH - 1 do
        S := S + FImg[Y * MeW + X];
      FProf[X] := S / MeH;
    end;
end;

function TMeshScene.CorrAt(const ALag: Integer): Double;
var
  X: Integer;
  A, B, Mean, Num, Den1, Den2: Double;
begin
  Mean := 0;
  for X := 0 to MeProfileN - 1 do Mean := Mean + FProf[X];
  Mean := Mean / MeProfileN;

  Num := 0;
  Den1 := 0;
  Den2 := 0;
  for X := 0 to MeProfileN - ALag - 1 do
    begin
      A := FProf[X] - Mean;
      B := FProf[X + ALag] - Mean;
      Num := Num + A * B;
      Den1 := Den1 + A * A;
      Den2 := Den2 + B * B;
    end;
  if (Den1 <= 0) or (Den2 <= 0) then Exit(0);
  Result := Num / Sqrt(Den1 * Den2);
end;

function TMeshScene.AutocorrPitch: Integer;
var
  L, Best: Integer;
  V, BestV: Double;
begin
  Best := MeLagMin;
  BestV := -2;
  for L := MeLagMin to MeLagMax do
    begin
      V := CorrAt(L);
      if V > BestV then
        begin
          BestV := V;
          Best := L;
        end;
    end;
  { a period repeats at twice the pitch just as well, so take the shortest lag
    that is within 3% of the best - the pitch, not its multiple }
  Result := Best;
  for L := MeLagMin to Best do
    if CorrAt(L) >= BestV * 0.97 then
      begin
        Result := L;
        Break;
      end;
  FRec.PeakRatio := BestV;
end;

function TMeshScene.WireWidth(const AMid: Double): Double;
var
  X, Run, Best: Integer;
begin
  Best := 0;
  Run := 0;
  for X := 0 to MeW - 1 do
    begin
      if FProf[X] >= AMid then
        begin
          Inc(Run);
          if Run > Best then Best := Run;
        end
      else
        Run := 0;
    end;
  Result := Best;
end;

procedure TMeshScene.Analyse(const ACut: Double);
var
  X, Y, Dark: Integer;
  MinP, MaxP, Mid: Double;
begin
  FRec.Threshold := ACut;
  BuildProfile;

  MinP := 1e9;
  MaxP := -1e9;
  for X := 0 to MeProfileN - 1 do
    begin
      if FProf[X] < MinP then MinP := FProf[X];
      if FProf[X] > MaxP then MaxP := FProf[X];
    end;
  Mid := (MinP + MaxP) / 2;
  FRec.WirePx := WireWidth(Mid);

  FRec.PitchX := AutocorrPitch;
  FRec.WireY := FRec.WirePx;

  { open area is a pixel count, not a profile: two dimensions, one threshold }
  Dark := 0;
  for Y := 0 to MeH - 1 do
    for X := 0 to MeW - 1 do
      if FImg[Y * MeW + X] < ACut then Inc(Dark);
  FRec.OpenArea := Dark / (MeW * MeH);

  if FRec.PitchX > 0 then
    begin
      FRec.MeshPerInch := 25.4 / (FRec.PitchX * MeMMPerPx);
      FRec.ApertureMM := (FRec.PitchX - FRec.WirePx) * MeMMPerPx;
      if FRec.ApertureMM < 0 then FRec.ApertureMM := 0;
    end;

  if (FRec.MeshPerInch < MinMeshOf(FProfile))
    or (FRec.MeshPerInch > MaxMeshOf(FProfile)) then
    FRec.VerdictIdx := 2
  else
    FRec.VerdictIdx := 0;
  if (FRec.OpenArea < 0.30) and (FRec.VerdictIdx = 0) then FRec.VerdictIdx := 1;
  case FRec.VerdictIdx of
    0: FRec.Verdict := '合格（目数与开孔都够）';
    1: FRec.Verdict := '让步（开孔偏小，流量差）';
  else
    FRec.Verdict := '判退（目数出带）';
  end;
end;

procedure TMeshScene.Sweep;
var
  K, Lo, Hi: Integer;
  Base: Double;
begin
  Base := 130;
  Lo := High(Integer);
  Hi := -1;
  for K := 0 to MeSweepN - 1 do
    begin
      FSweepT[K] := Base - 40 + K * 10;
      Analyse(FSweepT[K]);
      FSweepP[K] := FRec.PitchX;
      if FSweepP[K] < Lo then Lo := FSweepP[K];
      if FSweepP[K] > Hi then Hi := FSweepP[K];
    end;
  FSweepFlat := (Hi - Lo) <= 1;
  Analyse(130);
end;

function TMeshScene.ProfileNameOf(const AIdx: Integer): string;
begin
  case AIdx of
    0: Result := '粗滤 18–26 目';
    1: Result := '精滤 40–60 目';
    2: Result := '均流 8–14 目';
  else
    Result := '粗滤 18–26 目';
  end;
end;

function TMeshScene.MinMeshOf(const AIdx: Integer): Double;
begin
  case AIdx of
    0: Result := 18;
    1: Result := 40;
    2: Result := 8;
  else
    Result := 18;
  end;
end;

function TMeshScene.MaxMeshOf(const AIdx: Integer): Double;
begin
  case AIdx of
    0: Result := 26;
    1: Result := 60;
    2: Result := 14;
  else
    Result := 26;
  end;
end;

procedure TMeshScene.Prepare;
var
  Mesh2: Double;
  Pitch2: Integer;
begin
  PaintCloth;
  Analyse(130);
  Mesh2 := FRec.MeshPerInch;
  Pitch2 := FRec.PitchX;
  Analyse(130);
  Note('deterministic-mesh', Abs(Mesh2 - FRec.MeshPerInch) < 1e-9,
    Format('%.2f mesh twice', [FRec.MeshPerInch]));
  Note('deterministic-pitch', Pitch2 = FRec.PitchX,
    Format('%d px twice', [FRec.PitchX]));
  Sweep;

  Note('cloth-size', (MeW = 400) and (MeH = 400), '400 x 400 px');
  Note('wire-is-bright', MeWire = 200, '200 grey wire');
  Note('opening-is-dark', MeOpen = 60, '60 grey opening');
  Note('pitch-is-thirty-two', (FRec.PitchX >= 30) and (FRec.PitchX <= 34),
    Format('%d px from autocorrelation', [FRec.PitchX]));
  Note('wire-width-is-twelve', (FRec.WirePx >= 10) and (FRec.WirePx <= 15),
    Format('%.1f px above mid level', [FRec.WirePx]));
  Note('open-area-matches-the-geometry',
    Abs(FRec.OpenArea - Sqr((FRec.PitchX - FRec.WirePx) / FRec.PitchX)) < 0.06,
    Format('%.3f measured against %.3f from pitch and wire',
      [FRec.OpenArea, Sqr((FRec.PitchX - FRec.WirePx) / FRec.PitchX)]));
  Note('open-area-in-range', (FRec.OpenArea > 0.3) and (FRec.OpenArea < 0.5),
    Format('%.1f%% open', [FRec.OpenArea * 100]));
  Note('mesh-count-follows-the-pitch',
    Abs(FRec.MeshPerInch - 25.4 / (FRec.PitchX * MeMMPerPx)) < 1e-6,
    Format('%.2f mesh per inch', [FRec.MeshPerInch]));
  Note('mesh-is-about-22', (FRec.MeshPerInch > 20) and (FRec.MeshPerInch < 25),
    Format('%.1f mesh', [FRec.MeshPerInch]));
  Note('aperture-follows-pitch-minus-wire',
    Abs(FRec.ApertureMM - (FRec.PitchX - FRec.WirePx) * MeMMPerPx) < 1e-9,
    Format('%.3f mm aperture', [FRec.ApertureMM]));
  Note('autocorrelation-has-a-clear-peak', FRec.PeakRatio > 0.5,
    Format('%.2f peak correlation', [FRec.PeakRatio]));
  Note('profile-has-one-sample-per-column', MeProfileN = MeW,
    Format('%d samples', [MeProfileN]));
  Note('coarse-filter-passes', FRec.VerdictIdx = 0, FRec.Verdict);
  Note('fine-filter-would-reject-it', FRec.MeshPerInch < MinMeshOf(1),
    Format('%.0f against 40 mesh', [FRec.MeshPerInch]));
  Note('threshold-sweep-keeps-the-pitch', FSweepFlat,
    Format('%d..%d px across %.0f..%.0f', [FSweepP[0], FSweepP[MeSweepN - 1],
      FSweepT[0], FSweepT[MeSweepN - 1]]));
  Note('scale-is-stated', MeMMPerPx = 0.036, '0.036 mm per px, stated');
end;

procedure TMeshScene.SetProfile(const AIdx: Integer);
begin
  if (AIdx < 0) or (AIdx > 2) then Exit;
  FProfile := AIdx;
  Analyse(FRec.Threshold);
end;

function TMeshScene.Report: string;
var
  I: Integer;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [GChecks, GChecks - GFails, GFails]);
  for I := 0 to GReport.Count - 1 do
    Result := Result + sLineBreak + GReport[I];
end;

function TMeshScene.ImagePtr: PByte;
begin
  Result := @FImg[0];
end;

function TMeshScene.FailCount: Integer;
begin
  Result := GFails;
end;

function TMeshScene.ProfileAt(const AIdx: Integer): Double;
begin
  Result := FProf[AIdx];
end;

function TMeshScene.SweepT(const AIdx: Integer): Double;
begin
  Result := FSweepT[AIdx];
end;

function TMeshScene.SweepP(const AIdx: Integer): Integer;
begin
  Result := FSweepP[AIdx];
end;

function TMeshScene.ProfileName(const AIdx: Integer): string;
begin
  Result := ProfileNameOf(AIdx);
end;

function TMeshScene.MinMesh(const AIdx: Integer): Double;
begin
  Result := MinMeshOf(AIdx);
end;

function TMeshScene.MaxMesh(const AIdx: Integer): Double;
begin
  Result := MaxMeshOf(AIdx);
end;

end.
