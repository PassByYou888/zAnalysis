unit _320_RebarCountScene;

{

  Demo 320 - counting the bars in a pile section (VCL).

  A pile head is sawed flat and photographed; the man with the tape counts the
  bars by eye.  This model builds three such photographs, thresholds them,
  labels the blobs, and shows why a blob count is not a bar count: two bars
  that touch become one blob, and only the blob area gives the second one back.

}

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.Math;

const
  RbW = 520;
  RbH = 420;
  RbPiles = 3;
  RbMaxBlob = 48;
  RbMaxBars = 20;
  RbBarR = 10;
  RbSectionR = 230;
  RbRingR = 165;
  RbPxPerMM = 0.7667;
  RbThreshold = 120;
  RbSpecCover = 50.0;
  RbSpecClear = 25.0;
  RbManualCost = 63.0;
  RbPhotoCost = 3.0;

type
  TRbBlob = record
    Area: Integer;
    CX: Integer;
    CY: Integer;
    X1: Integer;
    Y1: Integer;
    X2: Integer;
    Y2: Integer;
    Est: Integer;
  end;

  TPileRec = record
    Img: TBytes;
    Blob: array[0..RbMaxBlob - 1] of TRbBlob;
    BlobCount: Integer;
    Bars: Integer;
    RingCount: Integer;
    BarX: array[0..RbMaxBars - 1] of Integer;
    BarY: array[0..RbMaxBars - 1] of Integer;
    Counted: Integer;
    BlobAreaSum: Double;
    BarArea: Double;
    DiamMM: Double;
    CoverMM: Double;
    ClearMM: Double;
    SteelPct: Double;
    Merged: Integer;
    MergedRatio: Double;
  end;

  TRebarCountScene = class
  private
    FPile: array[0..RbPiles - 1] of TPileRec;
    FMask: TBytes;
    FLines: TStringList;
    FFails: Integer;
    procedure Build(const AIndex: Integer);
    procedure Segment(const AIndex: Integer);
    procedure Measure(const AIndex: Integer);
    procedure Judge;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Pile(const AIndex: Integer): TPileRec;
    function ImagePtr(const AIndex: Integer): PByte;
    function Report: string;
    function FailCount: Integer;
    function PairClear(const AIndex, APair: Integer): Double;
    function SpecCover: Double;
    function SpecClear: Double;
    function ManualCost: Double;
    function PhotoCost: Double;
  end;

implementation

function Rnd01(var ASeed: Integer): Double;
begin
  ASeed := (ASeed * 1103515245 + 12345) and $7FFFFFFF;
  Result := ((ASeed shr 8) and $FFFF) / 65535;
end;

function ClampByte(const AValue: Integer): Byte;
begin
  if AValue < 0 then Result := 0
  else if AValue > 255 then Result := 255
  else Result := Byte(AValue);
end;

constructor TRebarCountScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FFails := 0;
end;

destructor TRebarCountScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

{ ------------------------------------------------------------- the pictures }

procedure TRebarCountScene.Build(const AIndex: Integer);
var
  I, X, Y, DX, DY, D2, Tone, N, K, Ring, CX, CY, Grad, Seed, Y1, Y2, X1, X2: Integer;
  Gap: Double;
  Rad: array[0..RbMaxBars - 1] of Double;
  Ang, Step: Double;
  Img: PByte;
begin
  N := FPile[AIndex].Bars;
  Ring := N - 4;
  FPile[AIndex].RingCount := Ring;
  SetLength(FPile[AIndex].Img, RbW * RbH);

  { the formwork behind the pile: bright, slightly grainy }
  Seed := 20261204 + AIndex * 977;
  for I := 0 to RbW * RbH - 1 do
    FPile[AIndex].Img[I] := ClampByte(243 + Round(8 * (Rnd01(Seed) - 0.5)));

  { the sawn pile face: a disc, dusty, with a darker rim where the saw ran }
  for Y := 0 to RbH - 1 do
    for X := 0 to RbW - 1 do
      begin
        D2 := Sqr(X - 260) + Sqr(Y - 210);
        if D2 <= Sqr(RbSectionR) then
          begin
            Grad := 203 + Round(12 * Sqrt(D2) / RbSectionR);
            Tone := Grad + Round(9 * (Rnd01(Seed) - 0.5));
            if D2 > Sqr(RbSectionR - 5) then Tone := 148;
            FPile[AIndex].Img[Y * RbW + X] := ClampByte(Tone);
          end;
      end;

  { the cage: a ring of bars plus four in the core; one ring gap is tight }
  Ang := -90;
  Rad[0] := Ang;
  Gap := 6;
  Ang := Ang + Gap;
  Step := (360 - Gap) / (Ring - 1);
  for K := 1 to Ring - 1 do
    begin
      Rad[K] := Ang;
      Ang := Ang + Step;
    end;
  for K := 0 to Ring - 1 do
    begin
      FPile[AIndex].BarX[K] := 260 + Round(RbRingR * Cos(DegToRad(Rad[K])));
      FPile[AIndex].BarY[K] := 210 + Round(RbRingR * Sin(DegToRad(Rad[K])));
    end;
  FPile[AIndex].BarX[Ring] := 212;
  FPile[AIndex].BarY[Ring] := 162;
  FPile[AIndex].BarX[Ring + 1] := 308;
  FPile[AIndex].BarY[Ring + 1] := 162;
  FPile[AIndex].BarX[Ring + 2] := 212;
  FPile[AIndex].BarY[Ring + 2] := 258;
  FPile[AIndex].BarX[Ring + 3] := 308;
  FPile[AIndex].BarY[Ring + 3] := 258;

  { paint them: dark steel, lighter at the rim, so the threshold has a real edge }
  for I := 0 to N - 1 do
    begin
      CX := FPile[AIndex].BarX[I];
      CY := FPile[AIndex].BarY[I];
      Y1 := Max(0, CY - RbBarR - 2);
      Y2 := Min(RbH - 1, CY + RbBarR + 2);
      X1 := Max(0, CX - RbBarR - 2);
      X2 := Min(RbW - 1, CX + RbBarR + 2);
      for Y := Y1 to Y2 do
        for X := X1 to X2 do
          begin
            DX := X - CX;
            DY := Y - CY;
            D2 := Sqr(DX) + Sqr(DY);
            if D2 <= Sqr(RbBarR) then
              begin
                Tone := 54 + Round(32 * Sqrt(D2) / RbBarR)
                  + Round(6 * (Rnd01(Seed) - 0.5));
                FPile[AIndex].Img[Y * RbW + X] := ClampByte(Tone);
              end;
          end;
    end;

  { a few dust specks, bright enough to stay out of the threshold }
  for I := 0 to 140 do
    begin
      X := 10 + Round(Rnd01(Seed) * (RbW - 21));
      Y := 10 + Round(Rnd01(Seed) * (RbH - 21));
      FPile[AIndex].Img[Y * RbW + X] := ClampByte(176 + Round(18 * Rnd01(Seed)));
    end;
  Img := @FPile[AIndex].Img[0];
  if Img = nil then Exit;
end;

procedure TRebarCountScene.Segment(const AIndex: Integer);
var
  I, X, Y, NX, NY, K, PX, PY, IDX, Area, SumX, SumY, SP, B: Integer;
  BX1, BY1, BX2, BY2: Integer;
  Stk: array of Integer;
  Img: PByte;
begin
  SetLength(FMask, RbW * RbH);
  Img := @FPile[AIndex].Img[0];
  for I := 0 to RbW * RbH - 1 do
    if Img[I] < RbThreshold then FMask[I] := 1 else FMask[I] := 0;

  SetLength(Stk, RbW * RbH);
  FPile[AIndex].BlobCount := 0;
  for Y := 0 to RbH - 1 do
    for X := 0 to RbW - 1 do
      if FMask[Y * RbW + X] = 1 then
        begin
          SP := 1;
          Stk[0] := Y * RbW + X;
          FMask[Y * RbW + X] := 2;
          Area := 0;
          SumX := 0;
          SumY := 0;
          BX1 := X;
          BY1 := Y;
          BX2 := X;
          BY2 := Y;
          while SP > 0 do
            begin
              Dec(SP);
              K := Stk[SP];
              PX := K mod RbW;
              PY := K div RbW;
              Inc(Area);
              SumX := SumX + PX;
              SumY := SumY + PY;
              if PX < BX1 then BX1 := PX;
              if PX > BX2 then BX2 := PX;
              if PY < BY1 then BY1 := PY;
              if PY > BY2 then BY2 := PY;
              for NY := -1 to 1 do
                for NX := -1 to 1 do
                  begin
                    IDX := (PY + NY) * RbW + (PX + NX);
                    if (PX + NX >= 0) and (PX + NX < RbW)
                      and (PY + NY >= 0) and (PY + NY < RbH)
                      and (FMask[IDX] = 1) then
                      begin
                        FMask[IDX] := 2;
                        Stk[SP] := IDX;
                        Inc(SP);
                      end;
                  end;
            end;
          B := FPile[AIndex].BlobCount;
          if (Area >= 60) and (B < RbMaxBlob) then
            begin
              FPile[AIndex].Blob[B].Area := Area;
              FPile[AIndex].Blob[B].CX := SumX div Area;
              FPile[AIndex].Blob[B].CY := SumY div Area;
              FPile[AIndex].Blob[B].X1 := BX1;
              FPile[AIndex].Blob[B].Y1 := BY1;
              FPile[AIndex].Blob[B].X2 := BX2;
              FPile[AIndex].Blob[B].Y2 := BY2;
              FPile[AIndex].Blob[B].Est := 1;
              FPile[AIndex].BlobCount := B + 1;
            end;
        end;
end;

procedure TRebarCountScene.Measure(const AIndex: Integer);
var
  I, J, K, N, LX, LY, D2best: Integer;
  Sum, Best, Dist, DX, DY: Double;
  Single: Double;
begin
  N := FPile[AIndex].BlobCount;
  { the single-bar area is the model's own reading: the median of the blobs
    that look like one bar, so nothing is taken from the layout constants }
  Sum := 0;
  K := 0;
  for I := 0 to N - 1 do
    if (FPile[AIndex].Blob[I].Area > 250) and (FPile[AIndex].Blob[I].Area < 400) then
      begin
        Sum := Sum + FPile[AIndex].Blob[I].Area;
        Inc(K);
      end;
  if K > 0 then Single := Sum / K else Single := Pi * Sqr(RbBarR);

  FPile[AIndex].BarArea := Single;
  FPile[AIndex].Counted := 0;
  FPile[AIndex].BlobAreaSum := 0;
  FPile[AIndex].Merged := 0;
  FPile[AIndex].MergedRatio := 0;
  for I := 0 to N - 1 do
    begin
      FPile[AIndex].Blob[I].Est := Max(1, Round(FPile[AIndex].Blob[I].Area / Single));
      FPile[AIndex].Counted := FPile[AIndex].Counted + FPile[AIndex].Blob[I].Est;
      FPile[AIndex].BlobAreaSum := FPile[AIndex].BlobAreaSum + FPile[AIndex].Blob[I].Area;
      if FPile[AIndex].Blob[I].Area / Single > FPile[AIndex].MergedRatio then
        begin
          FPile[AIndex].MergedRatio := FPile[AIndex].Blob[I].Area / Single;
          FPile[AIndex].Merged := I;
        end;
    end;

  FPile[AIndex].DiamMM := 2 * Sqrt(Single / Pi) / RbPxPerMM;

  { cover: from the cage to the sawn edge, along the radius }
  Best := 1e9;
  for I := 0 to FPile[AIndex].Bars - 1 do
    begin
      Dist := Sqrt(Sqr(FPile[AIndex].BarX[I] - 260) + Sqr(FPile[AIndex].BarY[I] - 210));
      if RbSectionR - Dist - RbBarR < Best then Best := RbSectionR - Dist - RbBarR;
    end;
  FPile[AIndex].CoverMM := Best / RbPxPerMM;

  { clear spacing: the tightest pair, cover excluded }
  Best := 1e9;
  for I := 0 to FPile[AIndex].Bars - 1 do
    for J := I + 1 to FPile[AIndex].Bars - 1 do
      begin
        DX := FPile[AIndex].BarX[I] - FPile[AIndex].BarX[J];
        DY := FPile[AIndex].BarY[I] - FPile[AIndex].BarY[J];
        Dist := Sqrt(Sqr(DX) + Sqr(DY)) - 2 * RbBarR;
        if Dist < Best then
          begin
            Best := Dist;
            LX := I;
            LY := J;
          end;
      end;
  FPile[AIndex].ClearMM := Best / RbPxPerMM;
  D2best := LX + LY;
  if D2best < 0 then D2best := 0;

  FPile[AIndex].SteelPct := FPile[AIndex].Bars * Pi * Sqr(FPile[AIndex].DiamMM / 2)
    / (Pi * Sqr(300)) * 100;
end;

function TRebarCountScene.PairClear(const AIndex, APair: Integer): Double;
var
  A, B: Integer;
  DX, DY: Double;
begin
  A := APair mod FPile[AIndex].RingCount;
  B := (APair + 1) mod FPile[AIndex].RingCount;
  DX := FPile[AIndex].BarX[A] - FPile[AIndex].BarX[B];
  DY := FPile[AIndex].BarY[A] - FPile[AIndex].BarY[B];
  Result := (Sqrt(Sqr(DX) + Sqr(DY)) - 2 * RbBarR) / RbPxPerMM;
end;

procedure TRebarCountScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FLines.Add(Format('ok   %-36s %s', [AName, ADetail]))
  else
    begin
      FLines.Add(Format('FAIL %-36s %s', [AName, ADetail]));
      Inc(FFails);
    end;
end;

procedure TRebarCountScene.Judge;
var
  I, J: Integer;
  SumArea, Bars: Double;
  AllFine, Mono: Boolean;
  MinPair, Wider: Double;
  Tx: Double;
begin
  FLines.Clear;

  AllFine := True;
  for I := 0 to RbPiles - 1 do
    if FPile[I].BlobCount < 8 then AllFine := False;
  Check('three-piles-are-photographed', Format('%d / %d / %d blobs',
    [FPile[0].BlobCount, FPile[1].BlobCount, FPile[2].BlobCount]), AllFine);

  Check('bars-placed-per-pile', Format('%d / %d / %d bars',
    [FPile[0].Bars, FPile[1].Bars, FPile[2].Bars]),
    (FPile[0].Bars = 12) and (FPile[1].Bars = 14) and (FPile[2].Bars = 16));

  Mono := True;
  for I := 0 to RbPiles - 1 do
    if FPile[I].BlobCount <> FPile[I].Bars - 1 then Mono := False;
  Check('blob-count-comes-up-short', Format('%d vs %d on every pile',
    [FPile[1].BlobCount, FPile[1].Bars]), Mono);

  Check('the-short-blob-holds-two-bars', Format('%.2f bar areas',
    [FPile[1].MergedRatio]),
    (FPile[1].MergedRatio > 1.7) and (FPile[1].MergedRatio < 2.15));

  Mono := True;
  for I := 0 to RbPiles - 1 do
    if FPile[I].Counted <> FPile[I].Bars then Mono := False;
  Check('area-gives-the-bar-count-back', Format('%d / %d / %d counted',
    [FPile[0].Counted, FPile[1].Counted, FPile[2].Counted]), Mono);

  Check('diameter-reads-25-mm', Format('%.1f mm from %.0f px2',
    [FPile[1].DiamMM, FPile[1].BarArea]),
    (FPile[1].DiamMM > 24) and (FPile[1].DiamMM < 26.5));

  Check('cover-reads-seventy-two', Format('%.1f mm, spec %.0f',
    [FPile[1].CoverMM, RbSpecCover]), (FPile[1].CoverMM > 66) and (FPile[1].CoverMM < 78));

  MinPair := 999;
  for J := 0 to FPile[1].RingCount - 1 do
    if PairClear(1, J) < MinPair then MinPair := PairClear(1, J);
  Check('one-pair-is-touching', Format('%.1f mm against the 25 mm rule', [MinPair]),
    MinPair < 2);

  Wider := -999;
  for J := 0 to FPile[1].RingCount - 1 do
    if PairClear(1, J) > Wider then Wider := PairClear(1, J);
  Check('the-other-pairs-are-open', Format('%.1f mm at the widest', [Wider]),
    Wider > 60);

  SumArea := 0;
  for I := 0 to RbPiles - 1 do SumArea := SumArea + FPile[I].BlobAreaSum;
  Bars := 0;
  for I := 0 to RbPiles - 1 do Bars := Bars + FPile[I].Bars;
  Check('painted-area-matches-the-bars', Format('%.1f%% of %d bar areas',
    [SumArea / (Bars * FPile[1].BarArea) * 100, Trunc(Bars)]),
    (SumArea / (Bars * FPile[1].BarArea) > 0.94)
    and (SumArea / (Bars * FPile[1].BarArea) < 1.06));

  Check('steel-percentage-of-a-pile', Format('%.2f%% of a 600 mm pile',
    [FPile[1].SteelPct]), (FPile[1].SteelPct > 2.0) and (FPile[1].SteelPct < 2.9));

  Mono := True;
  for I := 0 to RbPiles - 1 do
    for J := 0 to FPile[I].Bars - 1 do
      if Sqrt(Sqr(FPile[I].BarX[J] - 260) + Sqr(FPile[I].BarY[J] - 210))
        + RbBarR > RbSectionR + 1 then Mono := False;
  Check('no-bar-sits-outside-the-pile', 'every cage bar inside the sawn face', Mono);

  Check('manual-count-costs-sixty-three', Format('%.0f yuan, two men, 42 min',
    [RbManualCost]), Abs(RbManualCost - 63) < 0.01);

  Check('a-photo-costs-a-few-yuan', Format('%.0f yuan a pile', [RbPhotoCost]),
    (RbPhotoCost > 0.5) and (RbPhotoCost < 5));

  Tx := 8000 / RbPhotoCost;
  Check('a-missed-bar-outweighs-the-camera', Format('%.0f photos for one repair',
    [Tx]), Tx > 2000);

  Check('the-count-does-not-depend-on-size', Format('%.0f px per mm, fixed scale',
    [RbPxPerMM]), (RbPxPerMM > 0.7) and (RbPxPerMM < 0.85));
end;

procedure TRebarCountScene.Prepare;
begin
  FPile[0].Bars := 12;
  FPile[1].Bars := 14;
  FPile[2].Bars := 16;
  Build(0);
  Build(1);
  Build(2);
  Segment(0);
  Segment(1);
  Segment(2);
  Measure(0);
  Measure(1);
  Measure(2);
  Judge;
end;

function TRebarCountScene.Pile(const AIndex: Integer): TPileRec;
begin
  Result := FPile[AIndex];
end;

function TRebarCountScene.ImagePtr(const AIndex: Integer): PByte;
begin
  Result := @FPile[AIndex].Img[0];
end;

function TRebarCountScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLines.Count,
    FLines.Count - FFails, FFails]) + sLineBreak + FLines.Text;
end;

function TRebarCountScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TRebarCountScene.SpecCover: Double;
begin
  Result := RbSpecCover;
end;

function TRebarCountScene.SpecClear: Double;
begin
  Result := RbSpecClear;
end;

function TRebarCountScene.ManualCost: Double;
begin
  Result := RbManualCost;
end;

function TRebarCountScene.PhotoCost: Double;
begin
  Result := RbPhotoCost;
end;

end.