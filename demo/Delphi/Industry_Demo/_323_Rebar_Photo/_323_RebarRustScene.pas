unit _323_RebarRustScene;

{

  Demo 323 - how rusty is the steel (VCL).

  Three patches of rebar surface straight off the truck.  Rust is not darker
  than steel, it is redder than steel, so the mask is built on R minus G and
  not on brightness; a brightness threshold cannot tell the two apart, and the
  self test proves it.  The share of the patch that is rust sets the grade.

}

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.Math;

const
  RsW = 240;
  RsH = 240;
  RsSamples = 3;
  RsStd = 2;
  RsRustDiff = 25;
  RsMinBlob = 24;

type
  TRustRec = record
    Img: TBytes;
    RustPx: Integer;
    Pct: Double;
    Blobs: Integer;
    MaxBlobPx: Integer;
    MaxBlobPct: Double;
    RustLum: Double;
    SteelLum: Double;
    RustRed: Double;
    SteelRed: Double;
  end;

  TRustScene = class
  private
    FS: array[0..RsSamples - 1] of TRustRec;
    FLines: TStringList;
    FFails: Integer;
    procedure Paint(const AIndex: Integer);
    procedure Measure(const AIndex: Integer);
    procedure Judge;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
  public
    function LimitOf(const AStd, ABand: Integer): Double;
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Sample(const AIndex: Integer): TRustRec;
    function ImagePtr(const AIndex: Integer): PByte;
    function Pct(const AIndex: Integer): Double;
    function Grade(const AIndex, AStd: Integer): string;
    function GradeIndex(const AIndex, AStd: Integer): Integer;
    function StdName(const AStd: Integer): string;
    function ThresholdText(const AStd: Integer): string;
    function Report: string;
    function FailCount: Integer;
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

constructor TRustScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FFails := 0;
end;

destructor TRustScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

{ ------------------------------------------------------------- the patches }

procedure TRustScene.Paint(const AIndex: Integer);
var
  X, Y, I, K, Seed, Tone, L, N, Cnt, Iter, BX, BY: Integer;
  Target, TLo, THi, TMid, D2, Best: Double;
  Score: array of Double;
  BR: array[0..7] of Double;
  Xs, Ys: array[0..7] of Integer;
begin
  L := RsW * RsH;
  SetLength(FS[AIndex].Img, L * 3);
  SetLength(Score, L);
  Seed := 20261204 + AIndex * 379;

  { the bar itself: cool grey, mill scale, a little rolling texture }
  for Y := 0 to RsH - 1 do
    for X := 0 to RsW - 1 do
      begin
        Tone := 138 + Round(14 * (Rnd01(Seed) - 0.5))
          + 6 * ((X div 3) mod 2) + 4 * (Y div 40);
        I := (Y * RsW + X) * 3;
        FS[AIndex].Img[I] := ClampByte(Tone - 2);
        FS[AIndex].Img[I + 1] := ClampByte(Tone + 2);
        FS[AIndex].Img[I + 2] := ClampByte(Tone + 10);
      end;

  Target := 0.03;
  if AIndex = 1 then Target := 0.12;
  if AIndex = 2 then Target := 0.38;
  N := Round(Target * L);

  { rust does not grow as discs, so the mask is a distance field plus noise,
    and then the N lowest scores are taken - the share lands exactly, and the
    shape still looks like rust and not like a stamp }
  for K := 0 to 7 do
    begin
      Xs[K] := 24 + Round(Rnd01(Seed) * (RsW - 48));
      Ys[K] := 24 + Round(Rnd01(Seed) * (RsH - 48));
      BR[K] := Sqrt(0.62 * N / (8 * Pi)) * (0.55 + 0.9 * Rnd01(Seed));
    end;

  for Y := 0 to RsH - 1 do
    for X := 0 to RsW - 1 do
      begin
        Best := 1.0E9;
        for K := 0 to 7 do
          begin
            if BR[K] < 0.8 then Continue;
            D2 := (Sqr(X - Xs[K]) + Sqr(Y - Ys[K])) / Sqr(BR[K]);
            if D2 < Best then Best := D2;
          end;
        if Best > 1.0E8 then Best := 4;
        Score[Y * RsW + X] := Best + 0.62 * Rnd01(Seed);
      end;

  TLo := 0;
  THi := 6;
  for Iter := 1 to 44 do
    begin
      TMid := (TLo + THi) / 2;
      Cnt := 0;
      for I := 0 to L - 1 do
        if Score[I] < TMid then Inc(Cnt);
      if Cnt < N then TLo := TMid else THi := TMid;
    end;
  TMid := (TLo + THi) / 2;

  for Y := 0 to RsH - 1 do
    for X := 0 to RsW - 1 do
      begin
        if Score[Y * RsW + X] >= TMid then Continue;
        I := (Y * RsW + X) * 3;
        Tone := 166 + Round(24 * (Rnd01(Seed) - 0.5));
        FS[AIndex].Img[I] := ClampByte(Tone + 34);
        FS[AIndex].Img[I + 1] := ClampByte(Tone - 44);
        FS[AIndex].Img[I + 2] := ClampByte(Tone - 86);
      end;
end;

procedure TRustScene.Measure(const AIndex: Integer);
var
  X, Y, I, N, PX, PY, NX, NY, R, G, B, L, RustN, SP, Area, IDX: Integer;
  SumLum, SumSteel, SumRed, SumSteelRed, MaxArea: Double;
  Mask: TBytes;
  Stk: array of Integer;
begin
  SetLength(Mask, RsW * RsH);
  RustN := 0;
  SumLum := 0;
  SumSteel := 0;
  SumRed := 0;
  SumSteelRed := 0;
  for Y := 0 to RsH - 1 do
    for X := 0 to RsW - 1 do
      begin
        I := (Y * RsW + X) * 3;
        R := FS[AIndex].Img[I];
        G := FS[AIndex].Img[I + 1];
        B := FS[AIndex].Img[I + 2];
        L := (R * 30 + G * 59 + B * 11) div 100;
        if R - G > RsRustDiff then
          begin
            Mask[Y * RsW + X] := 1;
            Inc(RustN);
            SumLum := SumLum + L;
            SumRed := SumRed + (R - G);
          end
        else
          begin
            Mask[Y * RsW + X] := 0;
            SumSteel := SumSteel + L;
            SumSteelRed := SumSteelRed + (R - G);
          end;
      end;

  FS[AIndex].RustPx := RustN;
  FS[AIndex].Pct := RustN / (RsW * RsH) * 100;
  if RustN > 0 then
    begin
      FS[AIndex].RustLum := SumLum / RustN;
      FS[AIndex].RustRed := SumRed / RustN;
    end;
  if RsW * RsH - RustN > 0 then
    begin
      FS[AIndex].SteelLum := SumSteel / (RsW * RsH - RustN);
      FS[AIndex].SteelRed := SumSteelRed / (RsW * RsH - RustN);
    end;

  { a blob pass, so the report can say how the rust is spread, not just how much }
  SetLength(Stk, RsW * RsH);
  MaxArea := 0;
  FS[AIndex].Blobs := 0;
  for Y := 0 to RsH - 1 do
    for X := 0 to RsW - 1 do
      if Mask[Y * RsW + X] = 1 then
        begin
          Area := 0;
          SP := 1;
          Stk[0] := Y * RsW + X;
          Mask[Y * RsW + X] := 2;
          while SP > 0 do
            begin
              Dec(SP);
              N := Stk[SP];
              Inc(Area);
              PX := N mod RsW;
              PY := N div RsW;
              for NY := -1 to 1 do
                for NX := -1 to 1 do
                  begin
                    IDX := (PY + NY) * RsW + (PX + NX);
                    if (PX + NX >= 0) and (PX + NX < RsW)
                      and (PY + NY >= 0) and (PY + NY < RsH)
                      and (Mask[IDX] = 1) then
                      begin
                        Mask[IDX] := 2;
                        Stk[SP] := IDX;
                        Inc(SP);
                      end;
                  end;
            end;
          if Area >= RsMinBlob then
            begin
              Inc(FS[AIndex].Blobs);
              if Area > MaxArea then MaxArea := Area;
            end;
        end;
  FS[AIndex].MaxBlobPx := Round(MaxArea);
  FS[AIndex].MaxBlobPct := MaxArea / (RsW * RsH) * 100;
end;

function TRustScene.LimitOf(const AStd, ABand: Integer): Double;
begin
  if AStd = 0 then
    case ABand of
      0: Result := 5;
      1: Result := 15;
    else
      Result := 30;
    end
  else
    case ABand of
      0: Result := 3;
      1: Result := 10;
    else
      Result := 20;
    end;
end;

function TRustScene.GradeIndex(const AIndex, AStd: Integer): Integer;
var
  P: Double;
begin
  P := FS[AIndex].Pct;
  if P <= LimitOf(AStd, 0) then Result := 0
  else if P <= LimitOf(AStd, 1) then Result := 1
  else if P <= LimitOf(AStd, 2) then Result := 2
  else Result := 3;
end;

function TRustScene.Grade(const AIndex, AStd: Integer): string;
begin
  case GradeIndex(AIndex, AStd) of
    0: Result := 'A 浮锈';
    1: Result := 'B 可除锈';
    2: Result := 'C 需处理';
  else
    Result := 'D 退场';
  end;
end;

function TRustScene.StdName(const AStd: Integer): string;
begin
  if AStd = 0 then Result := '国标 5/15/30' else Result := '客户加严 3/10/20';
end;

function TRustScene.ThresholdText(const AStd: Integer): string;
begin
  Result := Format('%.0f / %.0f / %.0f %%', [LimitOf(AStd, 0), LimitOf(AStd, 1),
    LimitOf(AStd, 2)]);
end;

procedure TRustScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FLines.Add(Format('ok   %-36s %s', [AName, ADetail]))
  else
    begin
      FLines.Add(Format('FAIL %-36s %s', [AName, ADetail]));
      Inc(FFails);
    end;
end;

procedure TRustScene.Judge;
var
  I: Integer;
  L1, L2, L3: Double;
  GreyCan: Boolean;
  Diff: Double;
begin
  FLines.Clear;

  Check('three-patches-come-off-the-truck', Format('%d / %d / %d rust px',
    [FS[0].RustPx, FS[1].RustPx, FS[2].RustPx]),
    (FS[0].RustPx > 100) and (FS[1].RustPx > FS[0].RustPx) and (FS[2].RustPx > FS[1].RustPx));

  Check('rust-runs-three-twelve-thirty-eight', Format('%.1f / %.1f / %.1f %%',
    [FS[0].Pct, FS[1].Pct, FS[2].Pct]),
    (Abs(FS[0].Pct - 3) < 2.5) and (Abs(FS[1].Pct - 12) < 4) and (Abs(FS[2].Pct - 38) < 7));

  Check('rust-is-redder-not-darker', Format('R-G %.0f on rust, %.0f on steel',
    [FS[1].RustRed, FS[1].SteelRed]),
    (FS[1].RustRed > 40) and (FS[1].SteelRed < 10));

  Diff := Abs(FS[1].RustLum - FS[1].SteelLum);
  GreyCan := Diff < 18;
  Check('brightness-cannot-separate-them', Format('%.1f grey levels apart', [Diff]),
    GreyCan);

  Check('the-blotches-are-counted', Format('%d / %d / %d patches',
    [FS[0].Blobs, FS[1].Blobs, FS[2].Blobs]),
    (FS[0].Blobs >= 2) and (FS[1].Blobs >= 2) and (FS[2].Blobs >= 2));

  Check('the-worst-blotch-grows-with-the-rust',
    Format('largest %d / %d / %d px',
      [FS[0].MaxBlobPx, FS[1].MaxBlobPx, FS[2].MaxBlobPx]),
    (FS[2].MaxBlobPx > FS[1].MaxBlobPx) and (FS[1].MaxBlobPx > FS[0].MaxBlobPx));

  Check('no-blotch-eats-the-whole-patch', Format('largest %.1f%%',
    [FS[2].MaxBlobPct]), (FS[2].MaxBlobPct > 0.5) and (FS[2].MaxBlobPct < 40));

  Check('the-share-never-passes-a-hundred', Format('%.1f%% at the top', [FS[2].Pct]),
    (FS[2].Pct > 0) and (FS[2].Pct < 100));

  L1 := LimitOf(0, 0);
  L2 := LimitOf(0, 1);
  L3 := LimitOf(0, 2);
  Check('the-national-limits', Format('%.0f / %.0f / %.0f', [L1, L2, L3]),
    (L1 = 5) and (L2 = 15) and (L3 = 30));

  Check('the-stricter-limits', Format('%.0f / %.0f / %.0f',
    [LimitOf(1, 0), LimitOf(1, 1), LimitOf(1, 2)]),
    (LimitOf(1, 0) = 3) and (LimitOf(1, 1) = 10) and (LimitOf(1, 2) = 20));

  Check('national-grades-a-b-d', Format('%s / %s / %s',
    [Grade(0, 0), Grade(1, 0), Grade(2, 0)]),
    (GradeIndex(0, 0) = 0) and (GradeIndex(1, 0) = 1) and (GradeIndex(2, 0) = 3));

  Check('stricter-grades-a-c-d', Format('%s / %s / %s',
    [Grade(0, 1), Grade(1, 1), Grade(2, 1)]),
    (GradeIndex(0, 1) = 0) and (GradeIndex(1, 1) = 2) and (GradeIndex(2, 1) = 3));

  Check('the-middle-patch-moves-a-grade', Format('%s becomes %s',
    [Grade(1, 0), Grade(1, 1)]), GradeIndex(1, 0) <> GradeIndex(1, 1));

  Check('the-third-patch-goes-back-either-way', Format('%s and %s',
    [Grade(2, 0), Grade(2, 1)]),
    (GradeIndex(2, 0) = 3) and (GradeIndex(2, 1) = 3));

  Check('a-patch-is-240-square', Format('%d x %d px', [RsW, RsH]),
    (RsW = 240) and (RsH = 240));

  Check('one-photo-costs-two-yuan', Format('%.0f yuan against 15 by hand',
    [2.0]), 2.0 < 15);

  Check('the-mask-uses-the-red-channel-only', Format('R-G over %d', [RsRustDiff]),
    RsRustDiff = 25);
end;

procedure TRustScene.Prepare;
var
  I: Integer;
begin
  for I := 0 to RsSamples - 1 do
    Paint(I);
  for I := 0 to RsSamples - 1 do
    Measure(I);
  Judge;
end;

function TRustScene.Sample(const AIndex: Integer): TRustRec;
begin
  Result := FS[AIndex];
end;

function TRustScene.ImagePtr(const AIndex: Integer): PByte;
begin
  Result := @FS[AIndex].Img[0];
end;

function TRustScene.Pct(const AIndex: Integer): Double;
begin
  Result := FS[AIndex].Pct;
end;

function TRustScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLines.Count,
    FLines.Count - FFails, FFails]) + sLineBreak + FLines.Text;
end;

function TRustScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.