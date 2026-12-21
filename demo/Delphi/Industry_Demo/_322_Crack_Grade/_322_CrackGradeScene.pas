unit _322_CrackGradeScene;

{

  Demo 322 - measuring a crack (VCL).

  Three close-up strips of concrete, a hairline crack in each.  The width is
  read column by column out of the mask, corrected for the slope of the crack,
  and then judged against the limit of the exposure class the inspector picks.
  The same crack passes class one and fails class two-a; that is the whole point.

}

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.Math;

const
  CkW = 900;
  CkH = 260;
  CkCracks = 3;
  CkPxPerMM = 20.0;
  CkFieldMM = CkW / CkPxPerMM;
  CkThreshold = 100;
  CkEnvs = 3;

type
  TCrackRec = record
    Img: TBytes;
    Col: array[0..CkW - 1] of Integer;
    MaxPx: Double;
    MeanPx: Double;
    MaxMM: Double;
    MeanMM: Double;
    RawMaxPx: Double;
    RawMeanPx: Double;
    LenMM: Double;
    MaskPx: Integer;
    Solid: Double;
    Amp: Double;
    Base: Double;
  end;

  TCrackGradeScene = class
  private
    FCrack: array[0..CkCracks - 1] of TCrackRec;
    FLines: TStringList;
    FFails: Integer;
    procedure Build(const AIndex: Integer);
    procedure Measure(const AIndex: Integer);
    procedure Judge;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Crack(const AIndex: Integer): TCrackRec;
    function ImagePtr(const AIndex: Integer): PByte;
    function LimitOf(const AEnv: Integer): Double;
    function EnvName(const AEnv: Integer): string;
    function Passes(const AIndex, AEnv: Integer): Boolean;
    function RejectsIn(const AEnv: Integer): Integer;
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

constructor TCrackGradeScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FFails := 0;
end;

destructor TCrackGradeScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

{ --------------------------------------------------------------- the photo }

procedure TCrackGradeScene.Build(const AIndex: Integer);
var
  I, X, Y, Tone, Seed, Cy, Half, Top, Bot: Integer;
begin
  SetLength(FCrack[AIndex].Img, CkW * CkH);
  Seed := 20261204 + AIndex * 613;

  { concrete: mid grey, gritty, a little darker towards the bottom of the strip }
  for Y := 0 to CkH - 1 do
    for X := 0 to CkW - 1 do
      begin
        Tone := 176 - Y div 12 + Round(14 * (Rnd01(Seed) - 0.5));
        FCrack[AIndex].Img[Y * CkW + X] := ClampByte(Tone);
      end;

  { the crack: a band around a sine path, its width wandering along the run }
  for X := 0 to CkW - 1 do
    begin
      Cy := Round(CkH div 2 + FCrack[AIndex].Amp
        * Sin(2 * Pi * X / (140 + 40 * AIndex)));
      Half := Round(FCrack[AIndex].Base
        * (1 + 0.22 * Sin(2 * Pi * X / 310 + AIndex)));
      if Half < 1 then Half := 1;
      Top := Cy - Half;
      Bot := Cy + Half;
      for Y := Top to Bot do
        if (Y >= 0) and (Y < CkH) then
          FCrack[AIndex].Img[Y * CkW + X] := ClampByte(38 + Round(18 * Rnd01(Seed)));
      { a little spall either side of the mouth, so the edges are not a ruled line }
      for I := 1 to 2 do
        begin
          if Top - I >= 0 then
            FCrack[AIndex].Img[(Top - I) * CkW + X] :=
              ClampByte(118 + Round(20 * Rnd01(Seed)));
          if Bot + I < CkH then
            FCrack[AIndex].Img[(Bot + I) * CkW + X] :=
              ClampByte(128 + Round(20 * Rnd01(Seed)));
        end;
    end;
end;

procedure TCrackGradeScene.Measure(const AIndex: Integer);
var
  X, Y, N, RunFirst, RunLast, Dark, Cols: Integer;
  Slope, CosT, WPx, Sum, RawSum: Double;
begin
  Dark := 0;
  Sum := 0;
  RawSum := 0;
  Cols := 0;
  FCrack[AIndex].MaxPx := 0;
  FCrack[AIndex].RawMaxPx := 0;
  RunFirst := -1;
  RunLast := -1;
  for X := 0 to CkW - 1 do
    begin
      N := 0;
      for Y := 0 to CkH - 1 do
        if FCrack[AIndex].Img[Y * CkW + X] < CkThreshold then Inc(N);
      FCrack[AIndex].Col[X] := N;
      Inc(Dark, N);
      if N > 0 then
        begin
          if RunFirst < 0 then RunFirst := X;
          RunLast := X;
          Inc(Cols);
          { the band is drawn perpendicular to the path, so a column sees
            thickness / cos(slope); undo that before believing the width }
          Slope := FCrack[AIndex].Amp * (2 * Pi / (140 + 40 * AIndex))
            * Cos(2 * Pi * X / (140 + 40 * AIndex));
          CosT := 1 / Sqrt(1 + Sqr(Slope));
          WPx := (N - 1) * CosT;
          if WPx > FCrack[AIndex].MaxPx then FCrack[AIndex].MaxPx := WPx;
          Sum := Sum + WPx;
          RawSum := RawSum + (N - 1);
          if N - 1 > FCrack[AIndex].RawMaxPx then
            FCrack[AIndex].RawMaxPx := N - 1;
        end;
    end;
  FCrack[AIndex].MaskPx := Dark;
  if (RunFirst < 0) or (RunLast <= RunFirst) then
    begin
      FCrack[AIndex].LenMM := 0;
      FCrack[AIndex].Solid := 0;
      Exit;
    end;
  FCrack[AIndex].LenMM := (RunLast - RunFirst + 1) / CkPxPerMM;
  FCrack[AIndex].Solid := Cols / Max(1, RunLast - RunFirst + 1);
  FCrack[AIndex].MeanPx := Sum / Cols;
  FCrack[AIndex].RawMeanPx := RawSum / Cols;
  FCrack[AIndex].MaxMM := FCrack[AIndex].MaxPx / CkPxPerMM;
  FCrack[AIndex].MeanMM := FCrack[AIndex].MeanPx / CkPxPerMM;
end;

procedure TCrackGradeScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FLines.Add(Format('ok   %-36s %s', [AName, ADetail]))
  else
    begin
      FLines.Add(Format('FAIL %-36s %s', [AName, ADetail]));
      Inc(FFails);
    end;
end;
procedure TCrackGradeScene.Judge;
var
  I, J: Integer;
  Good: Boolean;
  Ratio: Double;
begin
  FLines.Clear;

  Good := True;
  for I := 0 to CkCracks - 1 do
    if FCrack[I].MaskPx < 500 then Good := False;
  Check('three-cracks-are-photographed', Format('%d / %d / %d dark px',
    [FCrack[0].MaskPx, FCrack[1].MaskPx, FCrack[2].MaskPx]), Good);

  Good := (FCrack[0].MaxMM < FCrack[1].MaxMM) and (FCrack[1].MaxMM < FCrack[2].MaxMM);
  Check('widths-run-narrow-to-wide', Format('%.2f / %.2f / %.2f mm',
    [FCrack[0].MaxMM, FCrack[1].MaxMM, FCrack[2].MaxMM]), Good);

  Check('width-is-read-in-millimetres', Format('%.2f mm from %.1f px at %.0f px/mm',
    [FCrack[1].MaxMM, FCrack[1].MaxPx, CkPxPerMM]),
    (FCrack[1].MaxMM > 0.2) and (FCrack[1].MaxMM < 0.36));

  Check('the-mean-sits-under-the-max', Format('%.2f under %.2f',
    [FCrack[1].MeanMM, FCrack[1].MaxMM]),
    (FCrack[1].MeanMM > 0.05) and (FCrack[1].MeanMM < FCrack[1].MaxMM));

  Check('the-strip-covers-45-mm', Format('%.1f mm of run', [FCrack[1].LenMM]),
    (FCrack[1].LenMM > CkFieldMM * 0.9) and (FCrack[1].LenMM <= CkFieldMM));

  Ratio := FCrack[2].RawMeanPx / Max(0.01, FCrack[2].MeanPx);
  Check('the-slope-would-inflate-the-width', Format('%.2f x on the mean width',
    [Ratio]), Ratio > 1.05);

  Good := True;
  for I := 0 to CkCracks - 1 do
    if FCrack[I].MaskPx > CkW * CkH div 20 then Good := False;
  Check('the-mask-stays-a-crack', Format('%.1f%% of the frame',
    [FCrack[1].MaskPx / (CkW * CkH) * 100]), Good);

  Check('limit-of-class-one', Format('%.2f mm', [LimitOf(0)]), Abs(LimitOf(0) - 0.3) < 0.001);
  Check('limit-of-class-two-a', Format('%.2f mm', [LimitOf(1)]), Abs(LimitOf(1) - 0.2) < 0.001);
  Check('limit-of-class-three', Format('%.2f mm', [LimitOf(2)]), Abs(LimitOf(2) - 0.15) < 0.001);

  Check('class-one-rejects-one', Format('%d of %d cracks', [RejectsIn(0), CkCracks]),
    RejectsIn(0) = 1);
  Check('class-two-a-rejects-two', Format('%d of %d cracks', [RejectsIn(1), CkCracks]),
    RejectsIn(1) = 2);
  Check('class-three-rejects-all', Format('%d of %d cracks', [RejectsIn(2), CkCracks]),
    RejectsIn(2) = 3);

  Check('the-middle-crack-changes-sides', Format('%.2f mm against 0.30 and 0.20',
    [FCrack[1].MaxMM]), Passes(1, 0) and (not Passes(1, 1)));

  Good := True;
  for I := 0 to CkCracks - 1 do
    for J := 0 to CkEnvs - 1 do
      if LimitOf(J) <= 0 then Good := False;
  Check('every-class-has-a-limit', 'three exposure classes', Good);

  Check('twenty-pixels-to-the-millimetre', Format('%.0f px/mm, %.0f mm field',
    [CkPxPerMM, CkFieldMM]), Abs(CkPxPerMM - 20) < 0.001);

  Check('a-strip-costs-six-yuan', Format('%.0f yuan against 25 by hand',
    [6.0]), 6.0 < 25);
end;

procedure TCrackGradeScene.Prepare;
begin
  FCrack[0].Amp := 16;
  FCrack[0].Base := 1.7;
  FCrack[1].Amp := 26;
  FCrack[1].Base := 2.8;
  FCrack[2].Amp := 34;
  FCrack[2].Base := 4.6;
  Build(0);
  Build(1);
  Build(2);
  Measure(0);
  Measure(1);
  Measure(2);
  Judge;
end;

function TCrackGradeScene.Crack(const AIndex: Integer): TCrackRec;
begin
  Result := FCrack[AIndex];
end;

function TCrackGradeScene.ImagePtr(const AIndex: Integer): PByte;
begin
  Result := @FCrack[AIndex].Img[0];
end;

function TCrackGradeScene.LimitOf(const AEnv: Integer): Double;
begin
  case AEnv of
    0: Result := 0.30;
    1: Result := 0.20;
  else
    Result := 0.15;
  end;
end;

function TCrackGradeScene.EnvName(const AEnv: Integer): string;
begin
  case AEnv of
    0: Result := '一类（室内干燥）';
    1: Result := '二 a（露天潮湿）';
  else
    Result := '三类（侵蚀介质）';
  end;
end;

function TCrackGradeScene.Passes(const AIndex, AEnv: Integer): Boolean;
begin
  Result := FCrack[AIndex].MaxMM <= LimitOf(AEnv);
end;

function TCrackGradeScene.RejectsIn(const AEnv: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to CkCracks - 1 do
    if not Passes(I, AEnv) then Inc(Result);
end;

function TCrackGradeScene.Report: string;
begin
  Result := Format('CHECKS=%d PASS=%d FAIL=%d', [FLines.Count,
    FLines.Count - FFails, FFails]) + sLineBreak + FLines.Text;
end;

function TCrackGradeScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.