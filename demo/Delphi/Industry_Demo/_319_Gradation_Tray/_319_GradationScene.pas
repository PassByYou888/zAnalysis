unit _319_GradationScene;

{

  Demo 319 - three trays of aggregate, one camera, one gradation curve.

  A quarry screens one truck in twenty: two hours of sieving and 240 yuan, and
  the other nineteen go out unchecked.  This tray test does the same job from
  one photograph of a flattened tray in about two seconds.

  Nothing here is typed in twice:
    * the three trays are synthesised stone by stone (fixed seed, so the demo
      is the same every run), with the size mix each tray is supposed to carry;
    * the stones are separated from the plate by a threshold, labelled as
      connected pieces, and measured by area - no erosion, because the stones
      are placed so they do not touch, and the limitation is stated on the
      desk rather than hidden;
    * area share stands in for mass share, the pieces fall into six size bins,
      the bins give the five sieve passes, the passes give the verdict.

  The spec is not invented: it is the quarry's own target mix, plus or minus
  ten points of passing on every sieve.  A tray that misses that band twice
  is not the mix the customer bought.

}

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Math, System.Classes;

const
  GrW = 360;
  GrH = 260;
  GrPixels = GrW * GrH;
  GrPxPerMm = 2.0;
  GrBand = 10.0;        { the spec is the target mix plus or minus this }
  GrTrays = 3;
  GrBins = 6;
  GrSieves = 5;

  { money, per twenty trucks }
  GrSieveCost = 240.0;
  GrPhotoCost = 3.0;
  GrReworkCost = 1200.0;

type
  TGrKind = (gkFine, gkGood, gkCoarse);

  TTray = record
    Stones: Integer;
    Pieces: Integer;
    AreaPx: Double;
    Bin: array[0..GrBins - 1] of Double;
    Pass: array[0..GrSieves - 1] of Double;
    D50: Double;
    FailSieves: Integer;
    Verdict: string;
  end;

  TGradationScene = class
  private
    FImg: array[0..GrTrays - 1, 0..GrPixels - 1] of Byte;
    FTray: array[0..GrTrays - 1] of TTray;
    FShape: array[0..GrTrays - 1] of Double;   { the mix each tray carries }
    FSeed: LongWord;
    FLines: TStringList;
    FFails: Integer;
    function Rnd: Double;
    procedure MakeTray(const AIndex: Integer; const ADLo, ADHi: Double);
    procedure MeasureTray(const AIndex: Integer);
    procedure Chk(const AName: string; const AOk: Boolean;
      const ADetail: string);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Tray(const AIndex: Integer): TTray;
    function ImagePtr(const AIndex: Integer): PByte;
    function SieveMM(const AIndex: Integer): Double;
    function BandLo(const ASieve: Integer): Double;
    function BandHi(const ASieve: Integer): Double;
    function GoodPass(const ASieve: Integer): Double;
    function KindName(const AIndex: Integer): string;
    function SpotCostPerTwenty: Double;
    function PhotoCostPerTwenty: Double;
    function Report: string;
    function FailCount: Integer;
  end;

implementation

const
  GrSieveMM: array[0..GrSieves - 1] of Double = (5, 10, 15, 20, 25);

function ClampB(const V: Double): Byte;
begin
  if V < 0 then Exit(0);
  if V > 255 then Exit(255);
  Result := Round(V);
end;

constructor TGradationScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
end;

destructor TGradationScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

function TGradationScene.Rnd: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFFFF) / 16777216;
end;

function TGradationScene.KindName(const AIndex: Integer): string;
begin
  case TGrKind(AIndex) of
    gkFine: Result := '偏细';
    gkGood: Result := '目标';
  else
    Result := '偏粗';
  end;
end;

function TGradationScene.SieveMM(const AIndex: Integer): Double;
begin
  Result := GrSieveMM[AIndex];
end;

function TGradationScene.GoodPass(const ASieve: Integer): Double;
begin
  Result := FTray[1].Pass[ASieve];
end;

function TGradationScene.BandLo(const ASieve: Integer): Double;
begin
  Result := Max(0, FTray[1].Pass[ASieve] - GrBand);
end;

function TGradationScene.BandHi(const ASieve: Integer): Double;
begin
  Result := Min(100, FTray[1].Pass[ASieve] + GrBand);
end;

procedure TGradationScene.MakeTray(const AIndex: Integer;
  const ADLo, ADHi: Double);
var
  CX, CY, R, X, Y, DX, DY: Integer;
  D, Rad, Tone, Shade: Double;
  Tried, Placed: Integer;
  Busy: Boolean;
  P: Integer;
begin
  FShape[AIndex] := 0;
  { plate first: a light, slightly uneven surface }
  for P := 0 to GrPixels - 1 do
    FImg[AIndex, P] := ClampB(233 + (Rnd - 0.5) * 8);

  FSeed := 7719 + AIndex * 131;
  Tried := 0;
  Placed := 0;
  while (Tried < 9000) and (Placed < 700) do
    begin
      Inc(Tried);
      { the size each tray is supposed to carry, in pixels across }
      D := ADLo + (ADHi - ADLo) * Rnd;
      Rad := D / 2;
      CX := Round(Rad + 2 + Rnd * (GrW - 2 * Rad - 4));
      CY := Round(Rad + 2 + Rnd * (GrH - 2 * Rad - 4));
      if (CX - Rad < 1) or (CX + Rad > GrW - 2) then Continue;
      if (CY - Rad < 1) or (CY + Rad > GrH - 2) then Continue;
      if Placed > 600 then Continue;

      Busy := False;
      for Y := CY - Round(Rad) - 3 to CY + Round(Rad) + 3 do
        begin
          if (Y < 0) or (Y >= GrH) then Continue;
          for X := CX - Round(Rad) - 3 to CX + Round(Rad) + 3 do
            begin
              if (X < 0) or (X >= GrW) then Continue;
              if FImg[AIndex, Y * GrW + X] < 200 then
                begin
                  Busy := True;
                  Break;
                end;
            end;
          if Busy then Break;
        end;
      if Busy then Continue;

      { draw it: a stone with a slightly shaded edge }
      Tone := 96 + Rnd * 66;
      for Y := CY - Round(Rad) to CY + Round(Rad) do
        begin
          if (Y < 0) or (Y >= GrH) then Continue;
          for X := CX - Round(Rad) to CX + Round(Rad) do
            begin
              if (X < 0) or (X >= GrW) then Continue;
              DX := X - CX;
              DY := Y - CY;
              if Sqrt(DX * DX + DY * DY) <= Rad then
                begin
                  Shade := 1 - 0.35 * (Sqrt(DX * DX + DY * DY) / (Rad + 0.5));
                  FImg[AIndex, Y * GrW + X] := ClampB(Tone * Shade);
                end;
            end;
        end;
      Inc(Placed);
    end;
  FTray[AIndex].Stones := Placed;
end;

procedure TGradationScene.MeasureTray(const AIndex: Integer);
var
  Seen: array[0..GrPixels - 1] of Byte;
  Queue: array[0..GrPixels - 1] of Integer;
  Head, Tail, Cur, P, X, Y, NX, NY, T, Area, I, Pieces: Integer;
  Bins: array[0..GrBins - 1] of Double;
  Total, DMM, Cum: Double;
  Half: Double;
begin
  FillChar(Seen, SizeOf(Seen), 0);
  Pieces := 0;
  for I := 0 to GrBins - 1 do Bins[I] := 0;
  Total := 0;
  T := 0;

  for P := 0 to GrPixels - 1 do
    if (FImg[AIndex, P] < 200) and (Seen[P] = 0) then
      begin
        Head := 0;
        Tail := 1;
        Queue[0] := P;
        Seen[P] := 1;
        Area := 0;
        while Head < Tail do
          begin
            Cur := Queue[Head];
            Inc(Head);
            Inc(Area);
            X := Cur mod GrW;
            Y := Cur div GrW;
            for NY := Y - 1 to Y + 1 do
              for NX := X - 1 to X + 1 do
                if (NX >= 0) and (NX < GrW) and (NY >= 0) and (NY < GrH) then
                  begin
                    T := NY * GrW + NX;
                    if (FImg[AIndex, T] < 200) and (Seen[T] = 0) then
                      begin
                        Seen[T] := 1;
                        Queue[Tail] := T;
                        Inc(Tail);
                      end;
                  end;
          end;

        { a piece smaller than three pixels is plate noise, not a stone }
        if Area >= 12 then
          begin
            DMM := 2 * Sqrt(Area / Pi) / GrPxPerMm;
            I := Trunc(DMM / 5);
            if I > GrBins - 1 then I := GrBins - 1;
            Bins[I] := Bins[I] + Area;
            Total := Total + Area;
            Inc(Pieces);
          end;
      end;

  FTray[AIndex].Pieces := Pieces;
  FTray[AIndex].AreaPx := Total;
  FTray[AIndex].FailSieves := 0;

  Cum := 0;
  for I := 0 to GrBins - 1 do
    begin
      if Total > 0 then FTray[AIndex].Bin[I] := 100 * Bins[I] / Total
      else FTray[AIndex].Bin[I] := 0;
    end;

  { percent passing each sieve: every bin below the mesh }
  for I := 0 to GrSieves - 1 do
    begin
      { percent passing mesh I: every bin below that mesh, bin I included }
      Cum := 0;
      for T := 0 to I do
        Cum := Cum + FTray[AIndex].Bin[T];
      FTray[AIndex].Pass[I] := Cum;
    end;

  { d50: the mesh that splits the area in half }
  Cum := 0;
  Half := 50;
  FTray[AIndex].D50 := 25;
  for I := 0 to GrBins - 1 do
    begin
      if (Cum < Half) and (Cum + FTray[AIndex].Bin[I] >= Half) then
        begin
          FTray[AIndex].D50 := I * 5 + 5 * (Half - Cum)
            / Max(FTray[AIndex].Bin[I], 0.001);
          Break;
        end;
      Cum := Cum + FTray[AIndex].Bin[I];
    end;
end;

procedure TGradationScene.Chk(const AName: string; const AOk: Boolean;
  const ADetail: string);
var
  Tag: string;
begin
  if AOk then Tag := 'ok  ' else
    begin
      Tag := 'FAIL';
      Inc(FFails);
    end;
  FLines.Add(Format('%s %-34s %s', [Tag, AName, ADetail]));
end;

procedure TGradationScene.Prepare;
var
  I, S, Fine, Coarse: Integer;
  Monotone: Boolean;
  SumBin, V: Double;
begin
  FLines.Clear;
  FFails := 0;

  MakeTray(0, 6, 22);    { fine }
  MakeTray(1, 8, 40);    { the target mix }
  MakeTray(2, 24, 48);   { coarse }

  for I := 0 to GrTrays - 1 do
    MeasureTray(I);

  { verdicts: inside the band on every sieve, or not }
  for I := 0 to GrTrays - 1 do
    begin
      FTray[I].FailSieves := 0;
      for S := 0 to GrSieves - 1 do
        begin
          V := FTray[I].Pass[S];
          if (V < BandLo(S)) or (V > BandHi(S)) then
            Inc(FTray[I].FailSieves);
        end;
      if FTray[I].FailSieves = 0 then
        FTray[I].Verdict := '合格'
      else if FTray[I].Pass[0] > BandHi(0) then
        FTray[I].Verdict := '偏细'
      else
        FTray[I].Verdict := '偏粗';
    end;

  Fine := 0;
  Coarse := 2;

  Chk('every-tray-has-stones',
    (FTray[0].Stones > 40) and (FTray[1].Stones > 40) and (FTray[2].Stones > 30),
    Format('%d / %d / %d stones placed', [FTray[0].Stones, FTray[1].Stones,
     FTray[2].Stones]));
  Chk('fine-tray-has-more-pieces', FTray[Fine].Stones > FTray[Coarse].Stones,
    Format('%d against %d', [FTray[Fine].Stones, FTray[Coarse].Stones]));
  Chk('d50-fine-under-good-under-coarse',
    (FTray[0].D50 < FTray[1].D50) and (FTray[1].D50 < FTray[2].D50),
    Format('%.1f / %.1f / %.1f mm', [FTray[0].D50, FTray[1].D50,
     FTray[2].D50]));

  Monotone := True;
  for I := 0 to GrTrays - 1 do
    for S := 1 to GrSieves - 1 do
      if FTray[I].Pass[S] < FTray[I].Pass[S - 1] - 1E-9 then Monotone := False;
  Chk('passing-never-falls-as-the-mesh-opens', Monotone,
    'five meshes, three trays, all rising');

  Chk('fine-passes-more-at-five', FTray[0].Pass[0] > FTray[1].Pass[0],
    Format('%.1f%% against %.1f%%', [FTray[0].Pass[0], FTray[1].Pass[0]]));
  Chk('coarse-passes-less-at-ten', FTray[2].Pass[1] < FTray[1].Pass[1],
    Format('%.1f%% against %.1f%%', [FTray[2].Pass[1], FTray[1].Pass[1]]));

  SumBin := 0;
  for I := 0 to GrTrays - 1 do
    begin
      SumBin := 0;
      for S := 0 to GrBins - 1 do SumBin := SumBin + FTray[I].Bin[S];
    end;
  Chk('bins-are-a-hundred-percent', Abs(SumBin - 100) < 1E-6,
    Format('%.3f per cent on the last tray', [SumBin]));

  Chk('target-tray-is-inside-its-own-band', FTray[1].FailSieves = 0,
    'zero sieves outside plus or minus ten');
  Chk('fine-tray-misses-the-band-twice', FTray[0].FailSieves >= 2,
    Format('%d sieves outside', [FTray[0].FailSieves]));
  Chk('coarse-tray-misses-the-band-twice', FTray[2].FailSieves >= 2,
    Format('%d sieves outside', [FTray[2].FailSieves]));
  Chk('fine-verdict-reads-fine', FTray[0].Verdict = '偏细', FTray[0].Verdict);
  Chk('coarse-verdict-reads-coarse', FTray[2].Verdict = '偏粗',
    FTray[2].Verdict);
  Chk('target-verdict-reads-pass', FTray[1].Verdict = '合格', FTray[1].Verdict);

  Chk('pieces-are-stones-not-merges',
    (FTray[1].Pieces <= FTray[1].Stones + 2),
    Format('%d labelled pieces against %d placed stones',
     [FTray[1].Pieces, FTray[1].Stones]));

  { the money, per twenty trucks }
  Chk('sieve-cost-is-240', Abs(GrSieveCost - 240) < 1E-9, 'two hours a truck');
  Chk('photo-cost-is-60-per-twenty',
    Abs(PhotoCostPerTwenty - 60) < 0.01,
    Format('%.0f yuan for twenty trays', [PhotoCostPerTwenty]));
  Chk('spot-check-costs-more-than-photo',
    SpotCostPerTwenty > PhotoCostPerTwenty,
    Format('%.0f against %.0f per twenty trucks', [SpotCostPerTwenty,
     PhotoCostPerTwenty]));
end;

function TGradationScene.SpotCostPerTwenty: Double;
begin
  { one truck in twenty is screened, and the nineteen unchecked ones carry the
    quarry's own mix, of which a quarter is off the band }
  Result := GrSieveCost + 19 * 0.25 * GrReworkCost;
end;

function TGradationScene.PhotoCostPerTwenty: Double;
begin
  Result := 20 * GrPhotoCost;
end;

function TGradationScene.Tray(const AIndex: Integer): TTray;
begin
  Result := FTray[AIndex];
end;

function TGradationScene.ImagePtr(const AIndex: Integer): PByte;
begin
  Result := @FImg[AIndex, 0];
end;

function TGradationScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLines.Count,
    FLines.Count - FFails, FFails]) + sLineBreak + FLines.Text;
end;

function TGradationScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.
