{ ****************************************************************************** }
{ * Z.Industry.SPC                                                            * }
{ *                                                                            * }
{ * Statistical process control and process capability, the measurement half   * }
{ * of every "is this line healthy" question.                                  * }
{ *                                                                            * }
{ * Everything here follows the AIAG / ISO 22514 conventions used by Chinese   * }
{ * automotive and electronics suppliers, because those are the numbers a      * }
{ * customer's SQE will re-derive by hand:                                    * }
{ *   - Within-subgroup sigma is estimated from the average moving range      * }
{ *     (I-MR) or the average subgroup range (Xbar-R), never from the overall  * }
{ *     standard deviation. Mixing the two is the classic reason Cpk and Ppk   * }
{ *     disagree on the same data and nobody trusts the report.                * }
{ *   - d2/A2/D3/D4/E2 come from the published tables below (n = 2..10).       * }
{ *   - Nelson rules 1..8 are returned as a bit mask per point so a chart can  * }
{ *     paint the exact rule that fired instead of a generic red dot.          * }
{ *   - Probability of out-of-spec is computed with the normal CDF from        * }
{ *     Z.Learn (exact erf based), so the PPM number matches what a            * }
{ *     metrology lab reports.                                                 * }
{ *                                                                            * }
{ * Everything is deterministic and allocation-light: these functions run at   * }
{ * line rate (one call per part), so no exceptions, no string building in the * }
{ * hot path.                                                                  * }
{ ****************************************************************************** }

unit Z.Industry.SPC;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math, Classes,
  Z.Industry.Common, Z.Learn;

type
  TIndGroups = array of TIndFloatArray;

  { Nelson rule bits. Rule numbers follow Nelson's 1984 paper and the AIAG
    SPC manual, so a printed chart legend can be matched one to one. }
const
  SPCRuleBeyond3Sigma = 1;      { bit 0: 1 point beyond 3 sigma }
  SPCRuleNineSameSide = 2;      { bit 1: 9 points on the same side of centre }
  SPCRuleSixTrending = 4;       { bit 2: 6 points steadily increasing/decreasing }
  SPCRuleFourteenAlternating = 8; { bit 3: 14 points alternating up and down }
  SPCRuleTwoOfThreeBeyond2Sigma = 16; { bit 4 }
  SPCRuleFourOfFiveBeyond1Sigma = 32; { bit 5 }
  SPCRuleFifteenWithin1Sigma = 64;    { bit 6: 15 points hugging the centre line }
  SPCRuleEightBeyond1Sigma = 128;      { bit 7: 8 points outside 1 sigma }

type
  { Individuals / moving range chart. }
  TIndIMRChart = record
    Values: TIndFloatArray;
    Center: Double;
    MRBar: Double;
    SigmaWithin: Double;
    UCL, LCL: Double;
    MRUCL, MRLCL: Double;
    RuleFlags: TIndIntArray;
    Points: Integer;
    ViolationCount: Integer;
    BeyondLimitCount: Integer;
    Valid: Boolean;
    Message: string;
  end;

  { Xbar-R chart. One entry of Groups is one rational subgroup. }
  TIndXbarRChart = record
    SubgroupCount: Integer;
    SubgroupSize: Integer;
    Means: TIndFloatArray;
    Ranges: TIndFloatArray;
    GrandMean: Double;
    RBar: Double;
    SigmaWithin: Double;
    XUCL, XLCL: Double;
    RUCL, RLCL: Double;
    FlaggedSubgroups: TIndIntArray;
    Valid: Boolean;
    Message: string;
  end;

  { p chart for defectives per sample of varying size. }
  TIndPChart = record
    PBar: Double;
    SampleSizes: TIndIntArray;
    Proportions: TIndFloatArray;
    UCL, LCL: TIndFloatArray;
    FlaggedSamples: TIndIntArray;
    Valid: Boolean;
  end;

  { Process capability / performance indices. }
  TIndCapability = record
    Count: Integer;
    Mean: Double;
    LSL, USL: Double;
    SigmaWithin: Double;
    SigmaOverall: Double;
    Cp, Cpk: Double;
    Pp, Ppk: Double;
    Cpu, Cpl, Ppu, Ppl: Double;
    PPMWithin, PPMOverall: Double;
    SigmaLevel: Double;
    Verdict: TIndVerdict;
    Message: string;
    Valid: Boolean;
  end;

  { Gage repeatability and reproducibility (average range method). }
  TIndGRR = record
    Parts, Operators, Trials: Integer;
    EV, AV, GRR, PV, TV: Double;
    PercentEV, PercentAV, PercentGRR: Double;
    NDC: Double;
    Verdict: TIndVerdict;
    Valid: Boolean;
    Message: string;
  end;

{ d2 factor: expected range of n standard normal samples, n = 2..10. }
function SPCd2(const N: Integer): Double;
{ A2 = 3 / (d2 * sqrt(n)): Xbar chart limit factor. }
function SPCA2(const N: Integer): Double;
{ E2 = 3 / d2: individuals chart limit factor. }
function SPCE2(const N: Integer): Double;
{ D3 / D4: R chart limit factors (D3 is 0 for n <= 6). }
function SPCD3(const N: Integer): Double;
function SPCD4(const N: Integer): Double;

{ I-MR chart. Values are individual measurements in time order. }
function BuildIMRChart(const Values: TIndFloatArray;
  out Chart: TIndIMRChart; const SigmaMultiple: Double = 3.0): Boolean;

{ Xbar-R chart from rational subgroups. Subgroups may differ in size only
  when all sizes equal the mode; otherwise the chart is refused, because
  A2/d2 depend on n and silently mixing them corrupts the limits. }
function BuildXbarRChart(const Groups: TIndGroups;
  out Chart: TIndXbarRChart): Boolean;

{ p chart. SampleSizes must match Defectives in length and be > 0. }
function BuildPChart(const Defectives, SampleSizes: TIndIntArray;
  out Chart: TIndPChart): Boolean;

{ Nelson rule flags for a series already normalised by Center/Sigma.
  Returns a bit mask per point, 0 when nothing fired. }
function SPCRuleFlags(const Values: TIndFloatArray;
  const Center, Sigma: Double): TIndIntArray;

{ Cp/Cpk/Pp/Ppk and PPM for a single characteristic.
  Pass USL or LSL as 0 when the limit does not exist (e.g. flatness has only
  one); the corresponding one-sided index is still reported. Always give the
  real limit value when both exist, even if it is negative. }
function ComputeCapability(const Values: TIndFloatArray;
  const LSL, USL: Double;
  const LimitExistsLSL: Boolean = True;
  const LimitExistsUSL: Boolean = True): TIndCapability;

{ Gage R&R. Measurements are ordered part-major:
  index = (Part * Operators + Operator) * Trials + Trial. }
function ComputeGRR(const Measurements: TIndFloatArray;
  const Parts, Operators, Trials: Integer;
  out GRR: TIndGRR): Boolean;

implementation

{ Published constants, AIAG MSA 4th edition tables and ISO 22514-2. Arrays
  start at n = 2 so index arithmetic stays readable. }
const
  CD2: array [2 .. 10] of Double =
    (1.128, 1.693, 2.059, 2.326, 2.534, 2.704, 2.847, 2.970, 3.078);
  CD3: array [2 .. 10] of Double =
    (0.000, 0.000, 0.000, 0.000, 0.000, 0.076, 0.136, 0.184, 0.223);
  CD4: array [2 .. 10] of Double =
    (3.267, 2.574, 2.282, 2.114, 2.004, 1.924, 1.864, 1.816, 1.777);
  CK1: array [2 .. 3] of Double = (0.5137, 0.5908);   { trials 2, 3 }
  CK2: array [2 .. 3] of Double = (0.7071, 0.5231);   { operators 2, 3 }
  CK3: array [2 .. 10] of Double =
    (0.7071, 0.5231, 0.4467, 0.4031, 0.3742, 0.3534, 0.3375, 0.3249, 0.3146);

function SPCd2(const N: Integer): Double;
begin
  if (N >= 2) and (N <= 10) then
      Result := CD2[N]
  else
      Result := 0;
end;

function SPCA2(const N: Integer): Double;
begin
  if (N >= 2) and (N <= 10) then
      Result := 3.0 / (CD2[N] * Sqrt(N))
  else
      Result := 0;
end;

function SPCE2(const N: Integer): Double;
begin
  if (N >= 2) and (N <= 10) then
      Result := 3.0 / CD2[N]
  else
      Result := 0;
end;

function SPCD3(const N: Integer): Double;
begin
  if (N >= 2) and (N <= 10) then
      Result := CD3[N]
  else
      Result := 0;
end;

function SPCD4(const N: Integer): Double;
begin
  if (N >= 2) and (N <= 10) then
      Result := CD4[N]
  else
      Result := 0;
end;

function SPCRuleFlags(const Values: TIndFloatArray;
  const Center, Sigma: Double): TIndIntArray;
var
  I, N, K: Integer;
  SameSide, PrevSide, Side: Integer;
  UpRun, DownRun, AltRun, Beyond1, Within1: Integer;
  TwoOfThree, FourOfFive: Integer;
begin
  N := Length(Values);
  SetLength(Result, N);
  for I := 0 to N - 1 do
      Result[I] := 0;
  if (N = 0) or (Sigma <= IndEps) then
      Exit;

  for I := 0 to N - 1 do
    begin
      if Abs(Values[I] - Center) > 3.0 * Sigma then
          Result[I] := Result[I] or SPCRuleBeyond3Sigma;
    end;

  { Rule 2: nine consecutive points strictly on one side. Side is +1 / -1 so
    that a point sitting exactly on the centre line breaks the run; the mask
    is applied to the whole offending window, not only its last point. }
  SameSide := 0;
  PrevSide := 0;
  for I := 0 to N - 1 do
    begin
      if Values[I] - Center > IndEps then
          Side := 1
      else if Center - Values[I] > IndEps then
          Side := -1
      else
          Side := 0;
      if (Side <> 0) and (Side = PrevSide) then
          Inc(SameSide)
      else if Side <> 0 then
          SameSide := 1
      else
          SameSide := 0;
      PrevSide := Side;
      if SameSide >= 9 then
        for K := I - 8 to I do
            Result[K] := Result[K] or SPCRuleNineSameSide;
    end;

  { Rule 3: six points monotonically rising or falling. }
  UpRun := 1;
  DownRun := 1;
  for I := 1 to N - 1 do
    begin
      if Values[I] > Values[I - 1] then
        begin
          Inc(UpRun);
          DownRun := 1;
        end
      else if Values[I] < Values[I - 1] then
        begin
          Inc(DownRun);
          UpRun := 1;
        end
      else
        begin
          UpRun := 1;
          DownRun := 1;
        end;
      if (UpRun >= 6) or (DownRun >= 6) then
        for K := Max(I - 5, 0) to I do
            Result[K] := Result[K] or SPCRuleSixTrending;
    end;

  { Rule 4: fourteen points alternating direction. }
  AltRun := 1;
  for I := 2 to N - 1 do
    begin
      if ((Values[I] > Values[I - 1]) and (Values[I - 1] < Values[I - 2])) or
         ((Values[I] < Values[I - 1]) and (Values[I - 1] > Values[I - 2])) then
          Inc(AltRun)
      else
          AltRun := 1;
      if AltRun >= 14 then
        for K := Max(I - 12, 0) to I do
            Result[K] := Result[K] or SPCRuleFourteenAlternating;
    end;

  { Rule 5: two of any three consecutive points beyond 2 sigma on one side. }
  for I := 2 to N - 1 do
    begin
      TwoOfThree := 0;
      if Values[I] - Center > 2.0 * Sigma then Inc(TwoOfThree);
      if Values[I - 1] - Center > 2.0 * Sigma then Inc(TwoOfThree);
      if Values[I - 2] - Center > 2.0 * Sigma then Inc(TwoOfThree);
      if TwoOfThree >= 2 then
          Result[I] := Result[I] or SPCRuleTwoOfThreeBeyond2Sigma;
      TwoOfThree := 0;
      if Center - Values[I] > 2.0 * Sigma then Inc(TwoOfThree);
      if Center - Values[I - 1] > 2.0 * Sigma then Inc(TwoOfThree);
      if Center - Values[I - 2] > 2.0 * Sigma then Inc(TwoOfThree);
      if TwoOfThree >= 2 then
          Result[I] := Result[I] or SPCRuleTwoOfThreeBeyond2Sigma;
    end;

  { Rule 6: four of any five consecutive points beyond 1 sigma on one side. }
  for I := 4 to N - 1 do
    begin
      FourOfFive := 0;
      for K := I - 4 to I do
        if Values[K] - Center > Sigma then
            Inc(FourOfFive);
      if FourOfFive >= 4 then
          Result[I] := Result[I] or SPCRuleFourOfFiveBeyond1Sigma;
      FourOfFive := 0;
      for K := I - 4 to I do
        if Center - Values[K] > Sigma then
            Inc(FourOfFive);
      if FourOfFive >= 4 then
          Result[I] := Result[I] or SPCRuleFourOfFiveBeyond1Sigma;
    end;

  { Rule 7: fifteen points inside 1 sigma (stratification / wrong sigma). }
  Within1 := 0;
  for I := 0 to N - 1 do
    begin
      if Abs(Values[I] - Center) < Sigma then
          Inc(Within1)
      else
          Within1 := 0;
      if Within1 >= 15 then
          Result[I] := Result[I] or SPCRuleFifteenWithin1Sigma;
    end;

  { Rule 8: eight points beyond 1 sigma on either side (mixture). }
  Beyond1 := 0;
  for I := 0 to N - 1 do
    begin
      if Abs(Values[I] - Center) > Sigma then
          Inc(Beyond1)
      else
          Beyond1 := 0;
      if Beyond1 >= 8 then
          Result[I] := Result[I] or SPCRuleEightBeyond1Sigma;
    end;
end;

function BuildIMRChart(const Values: TIndFloatArray;
  out Chart: TIndIMRChart; const SigmaMultiple: Double): Boolean;
var
  MR: TIndFloatArray;
  MRBar, S: Double;
  I: Integer;
begin
  FillChar(Chart, SizeOf(Chart), 0);
  Chart.Values := Copy(Values, 0, Length(Values));
  Chart.Points := Length(Values);
  Result := False;
  if Length(Values) < 2 then
    begin
      Chart.Message := 'need at least two measurements';
      Exit;
    end;
  MR := IndMovingRange(Values);
  if Length(MR) < 1 then
      Exit;
  MRBar := IndMean(MR);
  S := MRBar / SPCd2(2);
  Chart.Center := IndMean(Values);
  Chart.MRBar := MRBar;
  Chart.SigmaWithin := S;
  Chart.UCL := Chart.Center + SigmaMultiple * S;
  Chart.LCL := Chart.Center - SigmaMultiple * S;
  { Moving range limits use D3/D4 with n = 2 (the MR subgroup is a pair). }
  Chart.MRUCL := SPCD4(2) * MRBar;
  Chart.MRLCL := SPCD3(2) * MRBar;
  Chart.RuleFlags := SPCRuleFlags(Values, Chart.Center, S);
  if S > IndEps then
    for I := 0 to High(Chart.RuleFlags) do
      begin
        if Chart.RuleFlags[I] <> 0 then
            Inc(Chart.ViolationCount);
        if (Chart.RuleFlags[I] and SPCRuleBeyond3Sigma) <> 0 then
            Inc(Chart.BeyondLimitCount);
      end;
  Chart.Valid := True;
  Result := True;
end;

function BuildXbarRChart(const Groups: TIndGroups;
  out Chart: TIndXbarRChart): Boolean;
var
  I, J, N, N0: Integer;
  Sum, MinV, MaxV, TotalMean: Double;
  AllSame: Boolean;
  RBar, GrandMean: Double;
begin
  FillChar(Chart, SizeOf(Chart), 0);
  Chart.SubgroupCount := Length(Groups);
  Result := False;
  if Length(Groups) < 2 then
    begin
      Chart.Message := 'need at least two subgroups';
      Exit;
    end;
  N0 := Length(Groups[0]);
  AllSame := N0 >= 2;
  for I := 0 to High(Groups) do
    if Length(Groups[I]) <> N0 then
        AllSame := False;
  if not AllSame then
    begin
      Chart.Message := 'subgroups must share one size (2..10)';
      Exit;
    end;
  if (N0 < 2) or (N0 > 10) then
    begin
      Chart.Message := 'subgroup size outside the published d2 table';
      Exit;
    end;

  N := Length(Groups);
  SetLength(Chart.Means, N);
  SetLength(Chart.Ranges, N);
  TotalMean := 0;
  RBar := 0;
  for I := 0 to N - 1 do
    begin
      Sum := 0;
      MinV := Groups[I][0];
      MaxV := Groups[I][0];
      for J := 0 to N0 - 1 do
        begin
          Sum := Sum + Groups[I][J];
          if Groups[I][J] < MinV then MinV := Groups[I][J];
          if Groups[I][J] > MaxV then MaxV := Groups[I][J];
        end;
      Chart.Means[I] := Sum / N0;
      Chart.Ranges[I] := MaxV - MinV;
      TotalMean := TotalMean + Chart.Means[I];
      RBar := RBar + Chart.Ranges[I];
    end;
  GrandMean := TotalMean / N;
  RBar := RBar / N;
  Chart.GrandMean := GrandMean;
  Chart.RBar := RBar;
  Chart.SubgroupSize := N0;
  { Within sigma from Rbar/d2 is the only estimator the AIAG Xbar-R chart
    uses; it is deliberately blind to drift between subgroups so that a
    drifting process shows up as out-of-limit points instead of inflating
    the limits. }
  Chart.SigmaWithin := RBar / SPCd2(N0);
  Chart.XUCL := GrandMean + SPCA2(N0) * RBar;
  Chart.XLCL := GrandMean - SPCA2(N0) * RBar;
  Chart.RUCL := SPCD4(N0) * RBar;
  Chart.RLCL := SPCD3(N0) * RBar;

  J := 0;
  for I := 0 to N - 1 do
    if (Chart.Means[I] > Chart.XUCL) or (Chart.Means[I] < Chart.XLCL) or
       (Chart.Ranges[I] > Chart.RUCL) or (Chart.Ranges[I] < Chart.RLCL) then
      begin
        SetLength(Chart.FlaggedSubgroups, J + 1);
        Chart.FlaggedSubgroups[J] := I;
        Inc(J);
      end;
  Chart.Valid := True;
  Result := True;
end;

function BuildPChart(const Defectives, SampleSizes: TIndIntArray;
  out Chart: TIndPChart): Boolean;
var
  I, N: Integer;
  TotalDefect, TotalSize: Integer;
  PBar, SigmaI: Double;
begin
  FillChar(Chart, SizeOf(Chart), 0);
  Result := False;
  N := Min(Length(Defectives), Length(SampleSizes));
  if N < 2 then
      Exit;
  Chart.SampleSizes := Copy(SampleSizes, 0, N);
  Chart.Proportions := nil;
  Chart.UCL := nil;
  Chart.LCL := nil;
  TotalDefect := 0;
  TotalSize := 0;
  for I := 0 to N - 1 do
    begin
      if SampleSizes[I] <= 0 then
          Exit;
      Inc(TotalDefect, Defectives[I]);
      Inc(TotalSize, SampleSizes[I]);
    end;
  if TotalSize = 0 then
      Exit;
  { p bar is pooled over all samples: per-sample p would let one tiny sample
    dominate the centre line. }
  PBar := TotalDefect / TotalSize;
  Chart.PBar := PBar;
  SetLength(Chart.Proportions, N);
  SetLength(Chart.UCL, N);
  SetLength(Chart.LCL, N);
  for I := 0 to N - 1 do
    begin
      Chart.Proportions[I] := Defectives[I] / SampleSizes[I];
      { Variable sample size means per-point limits; this is the standard
        p-chart treatment, not an approximation. }
      SigmaI := Sqrt(PBar * (1 - PBar) / SampleSizes[I]);
      Chart.UCL[I] := PBar + 3 * SigmaI;
      Chart.LCL[I] := Max(0, PBar - 3 * SigmaI);
    end;
  N := 0;
  for I := 0 to High(Chart.Proportions) do
    if (Chart.Proportions[I] > Chart.UCL[I]) or (Chart.Proportions[I] < Chart.LCL[I]) then
      begin
        SetLength(Chart.FlaggedSamples, N + 1);
        Chart.FlaggedSamples[N] := I;
        Inc(N);
      end;
  Chart.Valid := True;
  Result := True;
end;

function ComputeCapability(const Values: TIndFloatArray;
  const LSL, USL: Double;
  const LimitExistsLSL, LimitExistsUSL: Boolean): TIndCapability;
var
  MR: TIndFloatArray;
  PPMHigh, PPMLow: Double;
  HasLSL, HasUSL: Boolean;
  Msg: TStringList;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Count := Length(Values);
  Result.LSL := LSL;
  Result.USL := USL;
  Result.Verdict := ivFail;
  HasLSL := LimitExistsLSL and (LSL <> 0);
  HasUSL := LimitExistsUSL and (USL <> 0);
  if Length(Values) < 2 then
    begin
      Result.Message := 'need at least two measurements';
      Exit;
    end;
  if (not HasLSL) and (not HasUSL) then
    begin
      Result.Message := 'no specification limit supplied';
      Exit;
    end;
  if HasLSL and HasUSL and (USL <= LSL) then
    begin
      Result.Message := 'USL must be greater than LSL';
      Exit;
    end;

  Result.Mean := IndMean(Values);
  Result.SigmaOverall := IndStdDev(Values);
  MR := IndMovingRange(Values);
  if Length(MR) > 0 then
      Result.SigmaWithin := IndMean(MR) / SPCd2(2)
  else
      Result.SigmaWithin := 0;
  { Fall back to the overall sigma only when the moving range is degenerate
    (all measurements identical). Otherwise the fallback would turn a
    perfectly stable process into a division by zero. }
  if (Result.SigmaWithin <= IndEps) and (Result.SigmaOverall > IndEps) then
    begin
      Result.SigmaWithin := Result.SigmaOverall;
      Result.Message := 'sigma within fell back to overall';
    end;

  if Result.SigmaWithin > IndEps then
    begin
      if HasLSL and HasUSL then
          Result.Cp := (USL - LSL) / (6 * Result.SigmaWithin);
      Result.Cpl := (Result.Mean - LSL) / (3 * Result.SigmaWithin);
      Result.Cpu := (USL - Result.Mean) / (3 * Result.SigmaWithin);
      if HasLSL and HasUSL then
          Result.Cpk := Min(Result.Cpl, Result.Cpu)
      else if HasUSL then
          Result.Cpk := Result.Cpu
      else
          Result.Cpk := Result.Cpl;
    end;

  if Result.SigmaOverall > IndEps then
    begin
      if HasLSL and HasUSL then
          Result.Pp := (USL - LSL) / (6 * Result.SigmaOverall);
      Result.Ppl := (Result.Mean - LSL) / (3 * Result.SigmaOverall);
      Result.Ppu := (USL - Result.Mean) / (3 * Result.SigmaOverall);
      if HasLSL and HasUSL then
          Result.Ppk := Min(Result.Ppl, Result.Ppu)
      else if HasUSL then
          Result.Ppk := Result.Ppu
      else
          Result.Ppk := Result.Ppl;
    end;

  { Out-of-spec fraction uses the normal tail integral. Erf based CDF from
    Z.Learn keeps this exact; a table approximation would disagree with the
    lab report in the 4th digit, which is exactly where PPM matters. }
  if Result.SigmaWithin > IndEps then
    begin
      PPMLow := 0;
      PPMHigh := 1 - NormalDistribution((USL - Result.Mean) / Result.SigmaWithin);
      if HasLSL then
          PPMLow := NormalDistribution((LSL - Result.Mean) / Result.SigmaWithin);
      Result.PPMWithin := (PPMHigh + PPMLow) * 1.0E6;
    end;
  if Result.SigmaOverall > IndEps then
    begin
      PPMLow := 0;
      PPMHigh := 1 - NormalDistribution((USL - Result.Mean) / Result.SigmaOverall);
      if HasLSL then
          PPMLow := NormalDistribution((LSL - Result.Mean) / Result.SigmaOverall);
      Result.PPMOverall := (PPMHigh + PPMLow) * 1.0E6;
    end;

  if Result.PPMWithin > 0 then
      Result.SigmaLevel := InvNormalDistribution(1 - Result.PPMWithin / 1.0E6)
  else
      Result.SigmaLevel := 6;

  if Result.Cpk >= 1.33 then
      Result.Verdict := ivPass
  else if Result.Cpk >= 1.0 then
      Result.Verdict := ivWarn
  else
      Result.Verdict := ivFail;

  { A capability index computed from fewer than 30 pieces is not a capability
    index; say so instead of letting a customer find out. }
  Msg := TStringList.Create;
  try
    if Length(Values) < 30 then
        Msg.Add('sample size ' + IntToStr(Length(Values)) + ' < 30: indicative only');
    if not HasLSL then
        Msg.Add('LSL missing: one-sided index reported');
    if not HasUSL then
        Msg.Add('USL missing: one-sided index reported');
    if Result.Message <> '' then
        Msg.Add(Result.Message);
    Result.Message := Trim(StringReplace(Msg.Text, sLineBreak, '; ', [rfReplaceAll]));
  finally
    Msg.Free;
  end;
  Result.Valid := True;
end;

function ComputeGRR(const Measurements: TIndFloatArray;
  const Parts, Operators, Trials: Integer;
  out GRR: TIndGRR): Boolean;
var
  PartAvg: TIndFloatArray;
  OperAvg: TIndFloatArray;
  CellRange: TIndFloatArray;
  I, P, O, T, Idx, CellIdx: Integer;
  Sum, MinV, MaxV, RBar, XDiff, Rp, EV, AV, PV, TV, K1, K2, K3: Double;
begin
  FillChar(GRR, SizeOf(GRR), 0);
  Result := False;
  if (Parts < 2) or (Parts > 10) or (Operators < 2) or (Operators > 3) or
     (Trials < 2) or (Trials > 3) then
    begin
      GRR.Message := 'parts 2..10, operators 2..3, trials 2..3 required';
      Exit;
    end;
  if Length(Measurements) <> Parts * Operators * Trials then
    begin
      GRR.Message := 'measurement count does not match parts*operators*trials';
      Exit;
    end;

  SetLength(PartAvg, Parts);
  SetLength(OperAvg, Operators);
  SetLength(CellRange, Parts * Operators);

  for P := 0 to Parts - 1 do
    begin
      Sum := 0;
      for O := 0 to Operators - 1 do
        begin
          CellIdx := P * Operators + O;
          MinV := Measurements[CellIdx * Trials];
          MaxV := MinV;
          for T := 0 to Trials - 1 do
            begin
              Idx := CellIdx * Trials + T;
              Sum := Sum + Measurements[Idx];
              if Measurements[Idx] < MinV then MinV := Measurements[Idx];
              if Measurements[Idx] > MaxV then MaxV := Measurements[Idx];
              OperAvg[O] := OperAvg[O] + Measurements[Idx];
            end;
          CellRange[CellIdx] := MaxV - MinV;
        end;
      PartAvg[P] := Sum / (Operators * Trials);
    end;

  for O := 0 to Operators - 1 do
      OperAvg[O] := OperAvg[O] / (Parts * Trials);

  RBar := IndMean(CellRange);
  XDiff := IndMaxValue(OperAvg) - IndMinValue(OperAvg);
  Rp := IndMaxValue(PartAvg) - IndMinValue(PartAvg);

  K1 := CK1[Trials];
  K2 := CK2[Operators];
  K3 := CK3[Parts];

  EV := RBar * K1;
  { AV is reported as 0 when the operator spread is smaller than the
    repeatability noise, because the squared term would otherwise go
    negative and produce a NaN that propagates into %GRR. }
  AV := Sqr(XDiff * K2) - Sqr(EV) / (Parts * Trials);
  if AV < 0 then
      AV := 0
  else
      AV := Sqrt(AV);
  GRR.EV := EV;
  GRR.AV := AV;
  PV := Rp * K3;
if PV < 0 then
      PV := 0;
  TV := Sqrt(Sqr(EV) + Sqr(AV) + Sqr(PV));
  GRR.GRR := Sqrt(Sqr(EV) + Sqr(AV));
  GRR.PV := PV;
  GRR.TV := TV;
  GRR.Parts := Parts;
  GRR.Operators := Operators;
  GRR.Trials := Trials;

  if TV > IndEps then
    begin
      GRR.PercentEV := EV / TV * 100;
      GRR.PercentAV := AV / TV * 100;
      GRR.PercentGRR := GRR.GRR / TV * 100;
      GRR.NDC := 1.41 * PV / Max(GRR.GRR, IndEps);
    end;

  if GRR.PercentGRR <= 10 then
      GRR.Verdict := ivPass
  else if GRR.PercentGRR <= 30 then
      GRR.Verdict := ivWarn
  else
      GRR.Verdict := ivFail;
  GRR.Valid := True;
  Result := True;
end;

end.
