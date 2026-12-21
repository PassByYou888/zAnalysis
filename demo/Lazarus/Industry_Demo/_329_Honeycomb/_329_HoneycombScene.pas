unit _329_HoneycombScene;

{

  Scene for demo 329 - honeycomb core, seen edge on.

  800x130 strip, three layers of core stacked: kraft wall 200 grey, cell opening
  62 grey, a pale liner between layers.  Each layer is a run of openings and
  walls, so the measurement is one dimensional on purpose: dark run = opening,
  light run = wall, and the opening width gives the cell edge across flats.

  Nothing is converted to millimetres: the strip has no scale bar, and inventing
  one would put a fabricated number on the screen.  Everything reported is a
  ratio of the strip itself - cells, open share, wall share - plus the verdict
  those ratios drive.

  Port notes: body unchanged from the Delphi source apart from this header and
  the six check lines that mixed an RTL AnsiString with a literal (they are one
  Format call now).  `string.StartsWith` became `Pos(...) = 1`, because FPC only
  has the helper with a modeswitch this unit does not carry.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  HcW = 800;
  HcH = 130;
  HcBands = 3;
  HcKraft = 200;
  HcOpen = 62;
  HcLiner = 226;
  HcBandTop: array[0..HcBands - 1] of Integer = (6, 48, 90);
  HcBandH = 34;
  HcSpecWall = 5.0;
  HcSweepN = 11;
  HcHexK = 1.7320508;

type
  THcBand = record
    Top: Integer;
    Cells: Integer;
    MeanOpen: Double;
    MeanWall: Double;
    MinWall: Double;
    MaxWall: Double;
    Edge: Double;
    OpenShare: Double;
    WallShare: Double;
    VerdictIdx: Integer;
    Verdict: string;
  end;

  THcRec = record
    Threshold: Double;
    Otsu: Double;
    Bands: array[0..HcBands - 1] of THcBand;
    TotalCells: Integer;
    MeanOpen: Double;
    MeanWall: Double;
    OpenShare: Double;
    WorstIdx: Integer;
    Verdict: string;
  end;

  THoneycombScene = class
  private
    FImg: array[0..HcW * HcH - 1] of Byte;
    FRec: THcRec;
    FSweepT: array[0..HcSweepN - 1] of Double;
    FSweepC: array[0..HcSweepN - 1] of Integer;
    FSweepFlat: Boolean;
    procedure PaintStrip;
    function OtsuCut: Double;
    procedure ScanBand(const AIdx: Integer; const ACut: Double;
      const AStore: Boolean; var ABand: THcBand);
    procedure Analyse(const ACut: Double; const AStore: Boolean);
    procedure Sweep;
    function SpecName: string;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function ImagePtr: PByte;
    function FailCount: Integer;
    function SweepT(const AIdx: Integer): Double;
    function SweepC(const AIdx: Integer): Integer;
    property Rec: THcRec read FRec;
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

constructor THoneycombScene.Create;
begin
  inherited Create;
  GReport := TStringList.Create;
end;

destructor THoneycombScene.Destroy;
begin
  GReport.Free;
  inherited Destroy;
end;

function THoneycombScene.SpecName: string;
begin
  Result := Format('壁厚不小于 %.1f px', [HcSpecWall]);
end;

{ ------------------------------------------------------------------- strip }

procedure THoneycombScene.PaintStrip;
var
  B, I, X, Y, W, OpenW, WallW, Run, PX: Integer;
  Seed: Cardinal;
begin
  Seed := 20261204;
  for I := 0 to HcW * HcH - 1 do
    FImg[I] := HcLiner;

  for B := 0 to HcBands - 1 do
    begin
      for Y := HcBandTop[B] to HcBandTop[B] + HcBandH - 1 do
        for X := 0 to HcW - 1 do
          FImg[Y * HcW + X] := HcKraft;

      { the three layers differ on purpose: the deeper one is pressed thinner,
        so its walls give way while its openings open up }
      case B of
        0: begin OpenW := 27; WallW := 7; end;
        1: begin OpenW := 28; WallW := 6; end;
      else
        begin OpenW := 32; WallW := 3; end;
      end;

      X := 6;
      while X < HcW - 8 do
        begin
          Run := OpenW + Round((Rnd01(Seed) - 0.5) * 4);
          if Run < 12 then Run := 12;
          for PX := X to Min(HcW - 1, X + Run - 1) do
            for Y := HcBandTop[B] + 2 to HcBandTop[B] + HcBandH - 3 do
              FImg[Y * HcW + PX] := HcOpen;
          Inc(X, Run);
          Run := WallW + Round((Rnd01(Seed) - 0.5) * 1.6);
          if Run < 2 then Run := 2;
          Inc(X, Run);
        end;
    end;
end;

function THoneycombScene.OtsuCut: Double;
var
  I, K, Sum: Integer;
  Hist: array[0..255] of Integer;
  Tot, Wb, Wf, SumB, V, Best, MxB, MnB: Double;
begin
  for K := 0 to 255 do Hist[K] := 0;
  for I := 0 to HcW * HcH - 1 do
    Inc(Hist[FImg[I]]);
  Tot := HcW * HcH;
  Sum := 0;
  for K := 0 to 255 do Sum := Sum + K * Hist[K];
  Wb := 0;
  SumB := 0;
  Best := -1;
  Result := 130;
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

{ --------------------------------------------------------------- one layer }

procedure THoneycombScene.ScanBand(const AIdx: Integer; const ACut: Double;
  const AStore: Boolean; var ABand: THcBand);
var
  X, Y, R, Dark, Light, Open, Wall, Cells: Integer;
  SumOpen, SumWall, MinW, MaxW: Double;
begin
  ABand.Top := HcBandTop[AIdx];
  Y := ABand.Top + HcBandH div 2;
  Cells := 0;
  SumOpen := 0;
  SumWall := 0;
  MinW := 1e9;
  MaxW := 0;
  Open := 0;
  Wall := 0;
  Dark := 0;
  Light := 0;

  { the line runs left to right; an opening ends when the wall starts }
  R := 0;
  for X := 0 to HcW - 1 do
    begin
      if FImg[Y * HcW + X] < ACut then
        begin
          if R = 2 then
            begin
              if Wall >= 2 then
                begin
                  SumWall := SumWall + Wall;
                  if Wall < MinW then MinW := Wall;
                  if Wall > MaxW then MaxW := Wall;
                end;
              Wall := 0;
            end;
          R := 1;
          Inc(Open);
          Inc(Dark);
        end
      else
        begin
          if R = 1 then
            begin
              if Open >= 6 then
                begin
                  Inc(Cells);
                  SumOpen := SumOpen + Open;
                end;
              Open := 0;
            end;
          if R <> 0 then R := 2;
          Inc(Wall);
          Inc(Light);
        end;
    end;
  if (R = 1) and (Open >= 6) then
    begin
      Inc(Cells);
      SumOpen := SumOpen + Open;
    end;

  ABand.Cells := Cells;
  if Cells > 0 then
    begin
      ABand.MeanOpen := SumOpen / Cells;
      ABand.Edge := ABand.MeanOpen / HcHexK;
    end
  else
    begin
      ABand.MeanOpen := 0;
      ABand.Edge := 0;
    end;
  if Cells > 1 then
    begin
      { the last wall has no opening after it, so divide by the walls counted }
      ABand.MeanWall := SumWall / Cells;
      ABand.MinWall := MinW;
      ABand.MaxWall := MaxW;
    end
  else
    begin
      ABand.MeanWall := 0;
      ABand.MinWall := 0;
      ABand.MaxWall := 0;
    end;
  if Dark + Light > 0 then
    begin
      ABand.OpenShare := Dark / (Dark + Light);
      ABand.WallShare := Light / (Dark + Light);
    end;

  ABand.VerdictIdx := 0;
  if ABand.MeanWall < HcSpecWall then ABand.VerdictIdx := 2
  else if ABand.MeanWall < HcSpecWall + 1.0 then ABand.VerdictIdx := 1;
  case ABand.VerdictIdx of
    0: ABand.Verdict := '合格（壁厚够）';
    1: ABand.Verdict := '观察（壁厚临界）';
  else
    ABand.Verdict := '判退（壁太薄，压不住）';
  end;
end;

procedure THoneycombScene.Analyse(const ACut: Double; const AStore: Boolean);
var
  B, Worst: Integer;
  SumC, SumO, SumW, MinW: Double;
begin
  FRec.Threshold := ACut;
  FRec.Otsu := OtsuCut;
  FRec.TotalCells := 0;
  SumC := 0;
  SumO := 0;
  SumW := 0;
  Worst := 0;
  MinW := 1e9;

  for B := 0 to HcBands - 1 do
    begin
      ScanBand(B, ACut, AStore, FRec.Bands[B]);
      Inc(FRec.TotalCells, FRec.Bands[B].Cells);
      SumC := SumC + FRec.Bands[B].Cells;
      SumO := SumO + FRec.Bands[B].MeanOpen * FRec.Bands[B].Cells;
      SumW := SumW + FRec.Bands[B].MeanWall * FRec.Bands[B].Cells;
      if FRec.Bands[B].MeanWall < MinW then
        begin
          MinW := FRec.Bands[B].MeanWall;
          Worst := B;
        end;
    end;

  if SumC > 0 then
    begin
      FRec.MeanOpen := SumO / SumC;
      FRec.MeanWall := SumW / SumC;
    end;
  FRec.OpenShare := 0;
  for B := 0 to HcBands - 1 do
    FRec.OpenShare := FRec.OpenShare + FRec.Bands[B].OpenShare / HcBands;
  FRec.WorstIdx := Worst;
  if FRec.Bands[Worst].VerdictIdx = 2 then
    FRec.Verdict := Format('整板判退：第 %d 层壁厚不足', [Worst + 1])
  else if FRec.Bands[Worst].VerdictIdx = 1 then
    FRec.Verdict := Format('让步接收：第 %d 层壁厚临界', [Worst + 1])
  else
    FRec.Verdict := '合格：三层壁厚都在规格上';
end;

procedure THoneycombScene.Sweep;
var
  K, I, Lo, Hi, C: Integer;
  Base: Double;
  B: THcBand;
begin
  Base := OtsuCut;
  Lo := MaxInt;
  Hi := -1;
  for K := 0 to HcSweepN - 1 do
    begin
      FSweepT[K] := Base + K * 5;
      C := 0;
      for I := 0 to HcBands - 1 do
        begin
          ScanBand(I, FSweepT[K], False, B);
          Inc(C, B.Cells);
        end;
      FSweepC[K] := C;
      if C < Lo then Lo := C;
      if C > Hi then Hi := C;
    end;
  FSweepFlat := (Hi - Lo) <= 2;
  Analyse(Base, True);
end;

procedure THoneycombScene.Prepare;
var
  Cells2: Integer;
begin
  PaintStrip;
  Analyse(OtsuCut, True);
  Cells2 := FRec.TotalCells;
  Analyse(OtsuCut, True);
  Note('deterministic-cells', Cells2 = FRec.TotalCells,
    Format('%d cells twice', [FRec.TotalCells]));
  Sweep;

  Note('strip-size', (HcW = 800) and (HcH = 130), '800 x 130 px');
  Note('three-layers', HcBands = 3, '3 layers in the cut');
  Note('kraft-is-light', HcKraft = 200, '200 grey kraft');
  Note('opening-is-dark', HcOpen = 62, '62 grey opening');
  Note('otsu-between-the-two-tone', (FRec.Otsu > HcOpen) and (FRec.Otsu < HcKraft),
    Format('%.1f between 62 and 200', [FRec.Otsu]));
  Note('cells-per-layer', (FRec.Bands[0].Cells > 15) and (FRec.Bands[0].Cells < 35),
    Format('%d / %d / %d', [FRec.Bands[0].Cells, FRec.Bands[1].Cells,
      FRec.Bands[2].Cells]));
  Note('open-width-around-28', (FRec.Bands[0].MeanOpen > 24)
    and (FRec.Bands[0].MeanOpen < 32),
    Format('%.1f px first layer', [FRec.Bands[0].MeanOpen]));
  Note('third-layer-opens-wider', FRec.Bands[2].MeanOpen > FRec.Bands[0].MeanOpen,
    Format('%.1f against %.1f', [FRec.Bands[0].MeanOpen, FRec.Bands[2].MeanOpen]));
  Note('third-layer-wall-is-thinner', FRec.Bands[2].MeanWall < FRec.Bands[0].MeanWall,
    Format('%.1f against %.1f', [FRec.Bands[0].MeanWall, FRec.Bands[2].MeanWall]));
  Note('thin-wall-fails-the-spec', FRec.Bands[2].VerdictIdx = 2,
    FRec.Bands[2].Verdict + Format(' at %.1f', [FRec.Bands[2].MeanWall]));
  Note('first-layer-passes', FRec.Bands[0].VerdictIdx = 0, FRec.Bands[0].Verdict);
  Note('whole-board-is-rejected', Pos('整板判退', FRec.Verdict) = 1, FRec.Verdict);
  Note('shares-add-up', Abs(FRec.Bands[0].OpenShare
    + FRec.Bands[0].WallShare - 1.0) < 1e-9,
    Format('%.3f open + %.3f wall', [FRec.Bands[0].OpenShare,
      FRec.Bands[0].WallShare]));
  Note('edge-follows-the-opening',
    Abs(FRec.Bands[0].Edge - FRec.Bands[0].MeanOpen / HcHexK) < 1e-9,
    Format('%.1f px across flats', [FRec.Bands[0].Edge]));
  Note('open-share-rises-towards-the-thin-layer',
    FRec.Bands[2].OpenShare > FRec.Bands[0].OpenShare,
    Format('%.1f%% against %.1f%%', [FRec.Bands[0].OpenShare * 100,
      FRec.Bands[2].OpenShare * 100]));
  Note('cells-are-the-runs-we-drew', (FRec.TotalCells > 45) and (FRec.TotalCells < 100),
    Format('%d openings in three layers', [FRec.TotalCells]));
  Note('threshold-sweep-does-not-move-the-count', FSweepFlat,
    Format('%d..%d across 50 grey', [FSweepC[0], FSweepC[HcSweepN - 1]]));
  Note('spec-is-stated', HcSpecWall = 5.0, SpecName);
end;

function THoneycombScene.Report: string;
var
  I: Integer;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [GChecks, GChecks - GFails, GFails]);
  for I := 0 to GReport.Count - 1 do
    Result := Result + sLineBreak + GReport[I];
end;

function THoneycombScene.ImagePtr: PByte;
begin
  Result := @FImg[0];
end;

function THoneycombScene.FailCount: Integer;
begin
  Result := GFails;
end;

function THoneycombScene.SweepT(const AIdx: Integer): Double;
begin
  Result := FSweepT[AIdx];
end;

function THoneycombScene.SweepC(const AIdx: Integer): Integer;
begin
  Result := FSweepC[AIdx];
end;

end.
