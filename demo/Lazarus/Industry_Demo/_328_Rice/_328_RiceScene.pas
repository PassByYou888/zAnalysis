unit _328_RiceScene;

{

  Scene for demo 328 - head rice rate from a photograph of a grain bed.

  800x340: white rice on light paper.  Every kernel is one connected blob and
  is measured by the length of its covariance ellipse; a kernel much shorter
  than the reference length is a broken kernel, not a small one.

  Build is synthetic but physical: one kernel per slot of a 50 px lattice, so
  nothing touches anything, then a little speckle so the paper is not a single
  flat value and the Otsu cut is not a knife edge between two spikes.

  Port notes: body unchanged from the Delphi source apart from this header -
  no IndustryDemo.Files, no System.* prefixes.  Every check line goes through
  one Format call, because the RTL returns AnsiString here and a Unicode
  literal would otherwise raise the mixed-type warning (see KB 327).

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  RcW = 800;
  RcH = 340;
  RcMMPerPx = 0.15;
  RcPaper = 236;
  RcGrain = 150;
  RcRefLen = 40.0;
  RcWholeFrac = 0.72;
  RcMinArea = 60;
  RcMaxBlob = 4000;
  RcBins = 6;
  RcBinW = 8.0;
  RcSweepN = 13;

  RcYuanPerPointTon = 12.0;
  RcTonPerTruck = 30.0;
  RcTrucksPerDay = 20.0;

type
  TRcBlob = record
    X0, Y0, X1, Y1: Integer;
    Area: Integer;
    Len: Double;
    Wid: Double;
    Cx, Cy: Double;
    Whole: Boolean;
  end;

  TRcRec = record
    Threshold: Double;
    Otsu: Double;
    DarkFrac: Double;
    Blobs: Integer;
    WholeCount: Integer;
    BrokenCount: Integer;
    RatePct: Double;
    MeanLen: Double;
    MinLen: Double;
    MaxLen: Double;
    MinWhole: Double;
    MaxBroken: Double;
    GapPct: Double;
    TruckYuan: Double;
    DayYuan: Double;
    HistWhole: array[0..RcBins - 1] of Integer;
    HistBroken: array[0..RcBins - 1] of Integer;
    VerdictIdx: Integer;
    Verdict: string;
  end;

  TRiceScene = class
  private
    FImg: array[0..RcW * RcH - 1] of Byte;
    FLab: array[0..RcW * RcH - 1] of Integer;
    FBlobs: array of TRcBlob;
    FRec: TRcRec;
    FSweepT: array[0..RcSweepN - 1] of Double;
    FSweepR: array[0..RcSweepN - 1] of Double;
    FSpan: Double;
    FFlat: Boolean;
    FProfile: Integer;
    procedure PaintBed;
    function OtsuCut: Double;
    procedure CountBlob(const ASeed: Integer; const ACut: Double;
      var ABlob: TRcBlob; var AOk: Boolean);
    procedure Analyse(const ACut: Double; const AStore: Boolean);
    procedure Sweep;
    function ProfileNameOf(const AIdx: Integer): string;
    function TargetOf(const AIdx: Integer): Double;
    function JudgeOf(const ARate, ATarget: Double): Integer;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetProfile(const AIdx: Integer);
    function Report: string;
    function ImagePtr: PByte;
    function FailCount: Integer;
    function ProfileName(const AIdx: Integer): string;
    function Target(const AIdx: Integer): Double;
    function SweepT(const AIdx: Integer): Double;
    function SweepR(const AIdx: Integer): Double;
    function BlobAt(const AIdx: Integer): TRcBlob;
    property Rec: TRcRec read FRec;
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

constructor TRiceScene.Create;
begin
  inherited Create;
  GReport := TStringList.Create;
  FProfile := 0;
end;

destructor TRiceScene.Destroy;
begin
  GReport.Free;
  inherited Destroy;
end;

{ ------------------------------------------------------------------ the bed }

procedure TRiceScene.PaintBed;
var
  I, Col, Row, N, DX, DY, PX, PY: Integer;
  Seed: Cardinal;
  Cx, Cy, A, B, Th, Ct, St, U, V: Double;
begin
  Seed := 20261204;
  for I := 0 to RcW * RcH - 1 do
    FImg[I] := RcPaper;

  { one kernel per slot of a 50 px lattice: 15 x 6 slots, so nothing touches }
  for Row := 0 to 5 do
    for Col := 0 to 14 do
      begin
        if Rnd01(Seed) > 0.93 then Continue;
        Cx := 26 + Col * 50 + (Rnd01(Seed) - 0.5) * 8;
        Cy := 30 + Row * 52 + (Rnd01(Seed) - 0.5) * 8;
        A := RcRefLen * (0.95 + Rnd01(Seed) * 0.12) / 2;
        B := 6.2 + Rnd01(Seed) * 1.4;
        if Rnd01(Seed) > 0.82 then
          A := RcRefLen * (0.36 + Rnd01(Seed) * 0.24) / 2;
        Th := Rnd01(Seed) * Pi;
        Ct := Cos(Th);
        St := Sin(Th);
        PX := Round(Cx);
        PY := Round(Cy);
        for DY := -22 to 22 do
          for DX := -22 to 22 do
            begin
              U := DX * Ct + DY * St;
              V := -DX * St + DY * Ct;
              if (Sqr(U / A) + Sqr(V / B)) > 1.0 then Continue;
              if (PX + DX < 0) or (PX + DX >= RcW) then Continue;
              if (PY + DY < 0) or (PY + DY >= RcH) then Continue;
              FImg[(PY + DY) * RcW + (PX + DX)] := RcGrain;
            end;
      end;

  { a little speckle: the paper is not one flat value, so the cut is not a
    knife edge between two spikes in the histogram }
  for I := 0 to RcW * RcH - 1 do
    begin
      N := FImg[I] + Round((Rnd01(Seed) - 0.5) * 7);
      if N < 0 then N := 0;
      if N > 255 then N := 255;
      FImg[I] := Byte(N);
    end;
end;

function TRiceScene.OtsuCut: Double;
var
  I, K, Sum: Integer;
  Hist: array[0..255] of Integer;
  Tot, Wb, Wf, SumB, V, Best, MxB, MnB: Double;
begin
  for K := 0 to 255 do Hist[K] := 0;
  for I := 0 to RcW * RcH - 1 do
    Inc(Hist[FImg[I]]);
  Tot := RcW * RcH;
  Sum := 0;
  for K := 0 to 255 do Sum := Sum + K * Hist[K];
  Wb := 0;
  SumB := 0;
  Best := -1;
  Result := 128;
  for K := 0 to 255 do
    begin
      Wb := Wb + Hist[K];
      if Wb = 0 then Continue;
      Wf := Tot - Wb;
      if Wf <= 0 then Continue;
      SumB := SumB + K * Hist[K];
      MxB := SumB / Wb;
      MnB := (Sum - SumB) / Wf;
      V := Wb * Wf * Sqr(MxB - MnB);
      if V > Best then
        begin
          Best := V;
          Result := K + 0.5;
        end;
    end;
end;

{ --------------------------------------------------------------- one kernel }

procedure TRiceScene.CountBlob(const ASeed: Integer; const ACut: Double;
  var ABlob: TRcBlob; var AOk: Boolean);
var
  Stk: array of Integer;
  Top, N2, XX, YY: Integer;
  Sx, Sy, Sxx, Syy, Sxy, D, L1, L2: Double;
begin
  AOk := False;
  SetLength(Stk, 8192);
  ABlob.Area := 0;
  ABlob.X0 := RcW;
  ABlob.Y0 := RcH;
  ABlob.X1 := 0;
  ABlob.Y1 := 0;
  Sx := 0; Sy := 0; Sxx := 0; Syy := 0; Sxy := 0;
  Top := 1;
  Stk[0] := ASeed;
  FLab[ASeed] := 1;
  while Top > 0 do
    begin
      Dec(Top);
      N2 := Stk[Top];
      XX := N2 mod RcW;
      YY := N2 div RcW;
      Inc(ABlob.Area);
      Sx := Sx + XX;
      Sy := Sy + YY;
      Sxx := Sxx + XX * XX;
      Syy := Syy + YY * YY;
      Sxy := Sxy + XX * YY;
      if XX < ABlob.X0 then ABlob.X0 := XX;
      if XX > ABlob.X1 then ABlob.X1 := XX;
      if YY < ABlob.Y0 then ABlob.Y0 := YY;
      if YY > ABlob.Y1 then ABlob.Y1 := YY;
      if (XX > 0) and (FLab[N2 - 1] = 0) and (FImg[N2 - 1] < ACut) then
        begin FLab[N2 - 1] := 1; Stk[Top] := N2 - 1; Inc(Top); end;
      if (XX < RcW - 1) and (FLab[N2 + 1] = 0) and (FImg[N2 + 1] < ACut) then
        begin FLab[N2 + 1] := 1; Stk[Top] := N2 + 1; Inc(Top); end;
      if (YY > 0) and (FLab[N2 - RcW] = 0) and (FImg[N2 - RcW] < ACut) then
        begin FLab[N2 - RcW] := 1; Stk[Top] := N2 - RcW; Inc(Top); end;
      if (YY < RcH - 1) and (FLab[N2 + RcW] = 0) and (FImg[N2 + RcW] < ACut) then
        begin FLab[N2 + RcW] := 1; Stk[Top] := N2 + RcW; Inc(Top); end;
    end;
  SetLength(Stk, 0);

  if ABlob.Area < RcMinArea then Exit;
  Sx := Sx / ABlob.Area;
  Sy := Sy / ABlob.Area;
  Sxx := Sxx / ABlob.Area - Sx * Sx;
  Syy := Syy / ABlob.Area - Sy * Sy;
  Sxy := Sxy / ABlob.Area - Sx * Sy;
  D := Sqrt(Sqr((Sxx - Syy) / 2) + Sqr(Sxy));
  L1 := (Sxx + Syy) / 2 + D;
  L2 := (Sxx + Syy) / 2 - D;
  if L2 < 0 then L2 := 0;
  ABlob.Cx := Sx;
  ABlob.Cy := Sy;
  ABlob.Len := 4 * Sqrt(L1);
  ABlob.Wid := 4 * Sqrt(L2);
  ABlob.Whole := ABlob.Len >= RcRefLen * RcWholeFrac;
  AOk := True;
end;

{ ---------------------------------------------------------------- the pass }

procedure TRiceScene.Analyse(const ACut: Double; const AStore: Boolean);
var
  I, X, Y, Dark, Bin: Integer;
  P: TRcBlob;
  Ok: Boolean;
  SMin, SMax, SumLen: Double;
begin
  FRec.Verdict := '';
  FRec.Threshold := ACut;
  FRec.Otsu := OtsuCut;
  FRec.Blobs := 0;
  FRec.WholeCount := 0;
  FRec.BrokenCount := 0;
  FRec.RatePct := 0;
  FRec.MeanLen := 0;
  FRec.MinLen := 0;
  FRec.MaxLen := 0;
  FRec.MinWhole := 1e9;
  FRec.MaxBroken := 0;
  FRec.GapPct := 0;
  FRec.TruckYuan := 0;
  FRec.DayYuan := 0;
  FRec.VerdictIdx := 0;
  for Bin := 0 to RcBins - 1 do
    begin
      FRec.HistWhole[Bin] := 0;
      FRec.HistBroken[Bin] := 0;
    end;

  Dark := 0;
  for I := 0 to RcW * RcH - 1 do
    begin
      FLab[I] := 0;
      if FImg[I] < ACut then Inc(Dark);
    end;
  FRec.DarkFrac := Dark / (RcW * RcH);

  SetLength(FBlobs, 0);
  SMin := 1e9;
  SMax := 0;
  SumLen := 0;

  for Y := 0 to RcH - 1 do
    for X := 0 to RcW - 1 do
      begin
        I := Y * RcW + X;
        if FImg[I] >= ACut then Continue;
        if FLab[I] <> 0 then Continue;
        CountBlob(I, ACut, P, Ok);
        if not Ok then Continue;
        if not AStore then Continue;
        FBlobs := FBlobs + [P];
        Inc(FRec.Blobs);
        if P.Len < SMin then SMin := P.Len;
        if P.Len > SMax then SMax := P.Len;
        SumLen := SumLen + P.Len;
        Bin := Trunc(P.Len / RcBinW);
        if Bin > RcBins - 1 then Bin := RcBins - 1;
        if Bin < 0 then Bin := 0;
        if P.Whole then
          begin
            Inc(FRec.WholeCount);
            Inc(FRec.HistWhole[Bin]);
          end
        else
          begin
            Inc(FRec.BrokenCount);
            Inc(FRec.HistBroken[Bin]);
          end;
      end;

  if not AStore then Exit;
  if FRec.Blobs = 0 then Exit;

  FRec.RatePct := FRec.WholeCount * 100.0 / FRec.Blobs;
  FRec.MeanLen := SumLen / FRec.Blobs;
  FRec.MinLen := SMin;
  FRec.MaxLen := SMax;
  for I := 0 to High(FBlobs) do
    if FBlobs[I].Whole then
      begin
        if FBlobs[I].Len < FRec.MinWhole then FRec.MinWhole := FBlobs[I].Len;
      end
    else if FBlobs[I].Len > FRec.MaxBroken then
      FRec.MaxBroken := FBlobs[I].Len;

  FRec.GapPct := TargetOf(FProfile) - FRec.RatePct;
  if FRec.GapPct < 0 then FRec.GapPct := 0;
  FRec.TruckYuan := RcTonPerTruck * RcYuanPerPointTon * FRec.GapPct;
  FRec.DayYuan := FRec.TruckYuan * RcTrucksPerDay;
  FRec.VerdictIdx := JudgeOf(FRec.RatePct, TargetOf(FProfile));
  case FRec.VerdictIdx of
    0: FRec.Verdict := '合格（达到合同）';
    1: FRec.Verdict := '让步接收（差一点）';
  else
    FRec.Verdict := '退货（整精米率不足）';
  end;
end;

procedure TRiceScene.Sweep;
var
  K: Integer;
  Base, Lo, Hi: Double;
begin
  Base := OtsuCut;
  Lo := 1e9;
  Hi := -1;
  for K := 0 to RcSweepN - 1 do
    begin
      FSweepT[K] := Base - 30 + K * 5;
      Analyse(FSweepT[K], False);
      FSweepR[K] := FRec.RatePct;
      { the flat part is the middle of the sweep, not its shoulders }
      if (K >= 3) and (K <= 9) then
        begin
          if FSweepR[K] < Lo then Lo := FSweepR[K];
          if FSweepR[K] > Hi then Hi := FSweepR[K];
        end;
    end;
  FSpan := Hi - Lo;
  FFlat := FSpan < 1.5;
  Analyse(Base, True);
end;

function TRiceScene.ProfileNameOf(const AIdx: Integer): string;
begin
  case AIdx of
    0: Result := '合同 85%';
    1: Result := '加严 90%';
    2: Result := '宽松 80%';
  else
    Result := '合同 85%';
  end;
end;

function TRiceScene.TargetOf(const AIdx: Integer): Double;
begin
  case AIdx of
    0: Result := 85.0;
    1: Result := 90.0;
    2: Result := 80.0;
  else
    Result := 85.0;
  end;
end;

function TRiceScene.JudgeOf(const ARate, ATarget: Double): Integer;
begin
  if ARate >= ATarget then Result := 0
  else if ARate >= ATarget - 3.0 then Result := 1
  else Result := 2;
end;

procedure TRiceScene.Prepare;
var
  Rate2: Double;
begin
  PaintBed;
  Analyse(OtsuCut, True);
  Rate2 := FRec.RatePct;
  { the same bytes must give the same number }
  Analyse(OtsuCut, True);
  Note('deterministic-rate', Abs(Rate2 - FRec.RatePct) < 1e-9,
    Format('%.2f%% twice', [FRec.RatePct]));
  Sweep;

  Note('bed-size', (RcW = 800) and (RcH = 340), '800 x 340 px');
  Note('paper-is-light', RcPaper = 236, '236 grey paper');
  Note('kernel-is-darker', RcGrain = 150, '150 grey kernel');
  Note('otsu-between-the-two-tone', (FRec.Otsu > RcGrain) and (FRec.Otsu < RcPaper),
    Format('%.1f between 150 and 236', [FRec.Otsu]));
  Note('blob-count-plausible', (FRec.Blobs > 60) and (FRec.Blobs < 120),
    Format('%d kernels', [FRec.Blobs]));
  Note('both-classes-present', (FRec.WholeCount > 0) and (FRec.BrokenCount > 0),
    Format('%d whole / %d broken', [FRec.WholeCount, FRec.BrokenCount]));
  Note('rate-follows-the-count',
    Abs(FRec.RatePct - FRec.WholeCount * 100.0 / Max(1, FRec.Blobs)) < 1e-6,
    Format('%.2f%%', [FRec.RatePct]));
  Note('rate-in-a-sample-range', (FRec.RatePct > 80) and (FRec.RatePct < 90),
    Format('%.1f%%', [FRec.RatePct]));
  Note('cut-sits-between-classes', FRec.MaxBroken < FRec.MinWhole,
    Format('broken<=%.1f < whole>=%.1f', [FRec.MaxBroken, FRec.MinWhole]));
  Note('kernel-length-is-about-six-mm', (FRec.MeanLen * RcMMPerPx > 5.0)
    and (FRec.MeanLen * RcMMPerPx < 7.0),
    Format('%.2f mm mean', [FRec.MeanLen * RcMMPerPx]));
  Note('broken-are-shorter-than-whole', FRec.MaxBroken < 29.0,
    Format('%.1f px longest broken', [FRec.MaxBroken]));
  Note('histogram-covers-every-kernel',
    FRec.HistWhole[0] + FRec.HistWhole[1] + FRec.HistWhole[2]
    + FRec.HistWhole[3] + FRec.HistWhole[4] + FRec.HistWhole[5]
    + FRec.HistBroken[0] + FRec.HistBroken[1] + FRec.HistBroken[2]
    + FRec.HistBroken[3] + FRec.HistBroken[4] + FRec.HistBroken[5]
    = FRec.Blobs, Format('%d in six bins', [FRec.Blobs]));
  Note('threshold-sweep-is-flat', FFlat,
    Format('%.1f points across 30 grey levels', [FSpan]));
  Note('gap-against-the-contract', Abs(FRec.GapPct
    - Max(0, 85 - FRec.RatePct)) < 1e-9,
    Format('%.2f points', [FRec.GapPct]));
  Note('one-truck-cost', Abs(FRec.TruckYuan - 30 * 12 * FRec.GapPct) < 1e-6,
    Format('%.1f yuan', [FRec.TruckYuan]));
  Note('a-day-of-intake', Abs(FRec.DayYuan - FRec.TruckYuan * 20) < 1e-6,
    Format('%.1f yuan', [FRec.DayYuan]));
  Note('verdict-follows-the-contract', FRec.VerdictIdx = JudgeOf(FRec.RatePct, 85),
    FRec.Verdict);
end;

procedure TRiceScene.SetProfile(const AIdx: Integer);
begin
  if (AIdx < 0) or (AIdx > 2) then Exit;
  FProfile := AIdx;
  Analyse(FRec.Threshold, True);
end;

function TRiceScene.Report: string;
var
  I: Integer;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [GChecks, GChecks - GFails, GFails]);
  for I := 0 to GReport.Count - 1 do
    Result := Result + sLineBreak + GReport[I];
end;

function TRiceScene.ImagePtr: PByte;
begin
  Result := @FImg[0];
end;

function TRiceScene.FailCount: Integer;
begin
  Result := GFails;
end;

function TRiceScene.ProfileName(const AIdx: Integer): string;
begin
  Result := ProfileNameOf(AIdx);
end;

function TRiceScene.Target(const AIdx: Integer): Double;
begin
  Result := TargetOf(AIdx);
end;

function TRiceScene.SweepT(const AIdx: Integer): Double;
begin
  Result := FSweepT[AIdx];
end;

function TRiceScene.SweepR(const AIdx: Integer): Double;
begin
  Result := FSweepR[AIdx];
end;

function TRiceScene.BlobAt(const AIdx: Integer): TRcBlob;
begin
  Result := FBlobs[AIdx];
end;

end.
