unit _325_CrackShapeScene;

{

  Demo 325 - the shape of a crack tells you why it opened (LCL port).

  Port notes: the body is the Delphi source unchanged apart from the header -
  no IndustryDemo.Files, no System.* prefixes.  It paints two grey patches,
  measures the components and judges them; it never touches a canvas.

  Two 320 x 320 patches off the same wall: one crack runs the full height in a
  single stroke, the other runs sideways in four pieces with gaps between
  them.  Width alone is not the answer - a 0.8 mm continuous crack in a column
  is a load problem, a 0.24 mm broken crack in a slab is usually drying
  shrinkage - so the report carries three numbers per crack: which way it
  runs, how much of it is one piece, and how wide it averages.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  CsW = 320;
  CsH = 320;
  CsSamples = 2;
  CsMMPerPx = 0.04;
  CsDarkCut = 90;
  CsMinArea = 40;
  CsLimits = 3;

type
  TCrackRec = record
    Img: TBytes;
    Area: Integer;
    Comps: Integer;
    MaxCompArea: Integer;
    MaxCompW: Integer;
    MaxCompH: Integer;
    TotalLen: Integer;
    Width: Double;
    WidthMM: Double;
    Frac: Double;
    Vertical: Boolean;
    VerdictIdx: Integer;
  end;

  TCrackShapeScene = class
  private
    FS: array[0..CsSamples - 1] of TCrackRec;
    FLines: TStringList;
    FFails: Integer;
    FLimit: Integer;
    procedure Paint(const AIndex: Integer);
    procedure Measure(const AIndex: Integer);
    procedure Judge;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetLimit(const AIndex: Integer);
    function Limit: Integer;
    function LimitOf(const AIndex: Integer): Double;
    function LimitText(const AIndex: Integer): string;
    function Sample(const AIndex: Integer): TCrackRec;
    function ImagePtr(const AIndex: Integer): PByte;
    function Direction(const AIndex: Integer): string;
    function Verdict(const AIndex: Integer): string;
    function VerdictIdx(const AIndex: Integer): Integer;
    function Pattern(const AIndex: Integer): string;
    function Name(const AIndex: Integer): string;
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

constructor TCrackShapeScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FFails := 0;
  FLimit := 1;
end;

destructor TCrackShapeScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

{ ---------------------------------------------------------------- the wall }

procedure TCrackShapeScene.Paint(const AIndex: Integer);
var
  X, Y, I, Seed, Tone, Half, Off, K, SegX, SegW: Integer;
  Segs: array[0..3] of Integer;
  Gaps: array[0..2] of Integer;
begin
  SetLength(FS[AIndex].Img, CsW * CsH);
  Seed := 20261205 + AIndex * 733;

  { concrete: bright, grainy, a few darker aggregate spots }
  for Y := 0 to CsH - 1 do
    for X := 0 to CsW - 1 do
      begin
        Tone := 196 + Round(22 * (Rnd01(Seed) - 0.5));
        FS[AIndex].Img[Y * CsW + X] := ClampByte(Tone);
      end;
  for K := 1 to 90 do
    begin
      X := Round(Rnd01(Seed) * (CsW - 1));
      Y := Round(Rnd01(Seed) * (CsH - 1));
      I := Y * CsW + X;
      FS[AIndex].Img[I] := ClampByte(178 + Round(10 * Rnd01(Seed)));
    end;

  if AIndex = 0 then
    begin
      { one stroke, top to bottom, 20 px wide, wandering a little }
      Half := 10;
      for Y := 0 to CsH - 1 do
        begin
          Off := Round(7 * Sin(Y / 43) + 3 * Sin(Y / 11));
          for X := Max(0, 160 + Off - Half) to Min(CsW - 1, 160 + Off + Half) do
            begin
              I := Y * CsW + X;
              FS[AIndex].Img[I] := ClampByte(34 + Round(14 * Rnd01(Seed)));
            end;
        end;
    end
  else
    begin
      { four pieces across the middle, with gaps - shrinkage, not load }
      Segs[0] := 46;
      Segs[1] := 58;
      Segs[2] := 52;
      Segs[3] := 60;
      Gaps[0] := 16;
      Gaps[1] := 13;
      Gaps[2] := 18;
      Half := 2;
      SegX := 18;
      for K := 0 to 3 do
        begin
          SegW := Segs[K];
          for X := SegX to Min(CsW - 1, SegX + SegW - 1) do
            begin
              Off := Round(3 * Sin(X / 9));
              for Y := Max(0, 160 + Off - Half) to Min(CsH - 1, 160 + Off + Half) do
                begin
                  I := Y * CsW + X;
                  FS[AIndex].Img[I] := ClampByte(34 + Round(14 * Rnd01(Seed)));
                end;
            end;
          if K < 3 then SegX := SegX + SegW + Gaps[K];
        end;
    end;
end;

{ ------------------------------------------------------------ the measure }

procedure TCrackShapeScene.Measure(const AIndex: Integer);
var
  X, Y, I, N, PX, PY, NX, NY, SP, Area, IDX, X1, Y1, X2, Y2, BigArea: Integer;
  Mask: TBytes;
  Stk: array of Integer;
  Total: Integer;
begin
  SetLength(Mask, CsW * CsH);
  for I := 0 to CsW * CsH - 1 do
    if FS[AIndex].Img[I] < CsDarkCut then Mask[I] := 1;

  SetLength(Stk, CsW * CsH);
  FS[AIndex].Area := 0;
  FS[AIndex].Comps := 0;
  FS[AIndex].MaxCompArea := 0;
  FS[AIndex].MaxCompW := 0;
  FS[AIndex].MaxCompH := 0;
  BigArea := 0;

  for Y := 0 to CsH - 1 do
    for X := 0 to CsW - 1 do
      if Mask[Y * CsW + X] = 1 then
        begin
          Area := 0;
          X1 := X;
          X2 := X;
          Y1 := Y;
          Y2 := Y;
          SP := 1;
          Stk[0] := Y * CsW + X;
          Mask[Y * CsW + X] := 2;
          while SP > 0 do
            begin
              Dec(SP);
              N := Stk[SP];
              Inc(Area);
              PX := N mod CsW;
              PY := N div CsW;
              if PX < X1 then X1 := PX;
              if PX > X2 then X2 := PX;
              if PY < Y1 then Y1 := PY;
              if PY > Y2 then Y2 := PY;
              for NY := -1 to 1 do
                for NX := -1 to 1 do
                  begin
                    if (NX = 0) and (NY = 0) then Continue;
                    IDX := (PY + NY) * CsW + (PX + NX);
                    if (PX + NX >= 0) and (PX + NX < CsW)
                      and (PY + NY >= 0) and (PY + NY < CsH)
                      and (Mask[IDX] = 1) then
                      begin
                        Mask[IDX] := 2;
                        Stk[SP] := IDX;
                        Inc(SP);
                      end;
                  end;
            end;
          Inc(FS[AIndex].Area, Area);
          if Area < CsMinArea then Continue;
          Inc(FS[AIndex].Comps);
          if Area > BigArea then
            begin
              BigArea := Area;
              FS[AIndex].MaxCompArea := Area;
              FS[AIndex].MaxCompW := X2 - X1 + 1;
              FS[AIndex].MaxCompH := Y2 - Y1 + 1;
            end;
        end;

  Total := FS[AIndex].Area;
  if Total = 0 then Exit;

  FS[AIndex].Frac := FS[AIndex].MaxCompArea / Total;
  FS[AIndex].Vertical := FS[AIndex].MaxCompH >= FS[AIndex].MaxCompW;

  { the length of the stroke is its long side, the width is area over length }
  if FS[AIndex].Vertical then FS[AIndex].TotalLen := FS[AIndex].MaxCompH
  else FS[AIndex].TotalLen := FS[AIndex].MaxCompW;
  if FS[AIndex].TotalLen > 0 then
    FS[AIndex].Width := FS[AIndex].MaxCompArea / FS[AIndex].TotalLen
  else
    FS[AIndex].Width := 0;
  FS[AIndex].WidthMM := FS[AIndex].Width * CsMMPerPx;
end;

{ --------------------------------------------------------------- the judge }

function TCrackShapeScene.LimitOf(const AIndex: Integer): Double;
begin
  case AIndex of
    0: Result := 0.30;
    1: Result := 0.60;
  else
    Result := 0.90;
  end;
end;

function TCrackShapeScene.LimitText(const AIndex: Integer): string;
begin
  Result := FormatFloat('0.00', LimitOf(AIndex)) + ' mm 限宽';
end;

function TCrackShapeScene.Name(const AIndex: Integer): string;
begin
  if AIndex = 0 then Result := '竖缝（柱面）'
  else Result := '横缝（板面）';
end;

function TCrackShapeScene.Direction(const AIndex: Integer): string;
begin
  if FS[AIndex].Vertical then Result := '竖向' else Result := '横向';
end;

function TCrackShapeScene.Pattern(const AIndex: Integer): string;
begin
  if FS[AIndex].Frac >= 0.95 then Result := '连续缝'
  else if FS[AIndex].Comps >= 3 then Result := '断续缝'
  else Result := '分段缝';
end;

function TCrackShapeScene.VerdictIdx(const AIndex: Integer): Integer;
var
  Wide, Contin: Boolean;
begin
  Wide := FS[AIndex].WidthMM > LimitOf(FLimit);
  Contin := FS[AIndex].Frac >= 0.95;
  if Wide and Contin then Result := 2
  else if Wide or Contin then Result := 1
  else Result := 0;
end;

function TCrackShapeScene.Verdict(const AIndex: Integer): string;
begin
  case VerdictIdx(AIndex) of
    0: Result := '观察';
    1: Result := '观察·加密监测';
  else
    Result := '需加固';
  end;
end;

procedure TCrackShapeScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then FLines.Add('ok   ' + AName + '  ' + ADetail)
  else
    begin
      FLines.Add('FAIL ' + AName + '  ' + ADetail);
      Inc(FFails);
    end;
end;

procedure TCrackShapeScene.Judge;
var
  I: Integer;
begin
  FLines.Clear;
  FFails := 0;

  Check('two-patches-of-320', Format('%d x %d px each', [CsW, CsH]),
    (Length(FS[0].Img) = CsW * CsH) and (Length(FS[1].Img) = CsW * CsH));

  Check('the-column-crack-runs-down', Format('%s, %d x %d px bbox',
    [Direction(0), FS[0].MaxCompW, FS[0].MaxCompH]), FS[0].Vertical);

  Check('the-slab-crack-runs-across', Format('%s, %d x %d px bbox',
    [Direction(1), FS[1].MaxCompW, FS[1].MaxCompH]), not FS[1].Vertical);

  Check('the-column-crack-is-one-piece', Format('%d pieces', [FS[0].Comps]),
    FS[0].Comps = 1);

  Check('the-slab-crack-is-four-pieces', Format('%d pieces', [FS[1].Comps]),
    FS[1].Comps = 4);

  Check('the-column-crack-is-continuous', Format('%.0f%% in one piece',
    [FS[0].Frac * 100]), FS[0].Frac >= 0.95);

  Check('the-slab-crack-is-broken', Format('%.0f%% in one piece',
    [FS[1].Frac * 100]), FS[1].Frac < 0.45);

  Check('the-column-crack-is-about-point-eight', Format('%.2f mm',
    [FS[0].WidthMM]), Abs(FS[0].WidthMM - 0.80) < 0.08);

  Check('the-slab-crack-is-about-a-quarter', Format('%.2f mm',
    [FS[1].WidthMM]), Abs(FS[1].WidthMM - 0.24) < 0.06);

  Check('width-narrows-by-more-than-three-times',
    Format('%.2f against %.2f mm', [FS[0].WidthMM, FS[1].WidthMM]),
    FS[0].WidthMM > FS[1].WidthMM * 3);

  SetLimit(1);
  Check('the-column-crack-needs-work', Verdict(0), VerdictIdx(0) = 2);
  Check('the-slab-crack-is-only-watched', Verdict(1), VerdictIdx(1) = 0);

  SetLimit(2);
  Check('a-ninety-hundredths-limit-drops-it-to-watch',
    Format('%s at %s', [Verdict(0), LimitText(2)]), VerdictIdx(0) = 1);
  SetLimit(0);
  Check('the-column-stays-condemned-at-thirty',
    Format('%s at %s', [Verdict(0), LimitText(0)]), VerdictIdx(0) = 2);
  SetLimit(1);

  Check('one-pixel-is-four-hundredths', Format('%.2f mm per px', [CsMMPerPx]),
    Abs(CsMMPerPx - 0.04) < 0.001);

  Check('the-crack-is-a-thin-line', Format('%.1f%% of the patch',
    [FS[0].Area / (CsW * CsH) * 100]), FS[0].Area / (CsW * CsH) * 100 < 15);

  I := FS[0].Comps - FS[1].Comps;
  Check('the-piece-count-tells-the-story',
    Format('%d fewer pieces on the column', [Abs(I)]), I < 0);

  Check('two-patterns-two-names', Format('%s / %s',
    [Pattern(0), Pattern(1)]), (Pattern(0) = '连续缝') and (Pattern(1) = '断续缝'));

  FLines.Insert(0, Format('CHECKS=%d PASS=%d FAIL=%d',
    [FLines.Count, FLines.Count - FFails, FFails]));
end;

{ --------------------------------------------------------------- the shell }

procedure TCrackShapeScene.Prepare;
var
  I: Integer;
begin
  for I := 0 to CsSamples - 1 do
    begin
      Paint(I);
      Measure(I);
    end;
  FLimit := 1;
  Judge;
end;

procedure TCrackShapeScene.SetLimit(const AIndex: Integer);
begin
  if (AIndex < 0) or (AIndex >= CsLimits) then Exit;
  FLimit := AIndex;
end;

function TCrackShapeScene.Limit: Integer;
begin
  Result := FLimit;
end;

function TCrackShapeScene.Sample(const AIndex: Integer): TCrackRec;
begin
  if (AIndex < 0) or (AIndex >= CsSamples) then
    begin
      Result.Img := nil;
      Result.Area := 0;
      Result.Comps := 0;
      Result.MaxCompArea := 0;
      Result.MaxCompW := 0;
      Result.MaxCompH := 0;
      Result.TotalLen := 0;
      Result.Width := 0;
      Result.WidthMM := 0;
      Result.Frac := 0;
      Result.Vertical := False;
      Result.VerdictIdx := 0;
    end
  else
    Result := FS[AIndex];
end;

function TCrackShapeScene.ImagePtr(const AIndex: Integer): PByte;
begin
  if (AIndex < 0) or (AIndex >= CsSamples) then Result := nil
  else if Length(FS[AIndex].Img) = 0 then Result := nil
  else Result := @FS[AIndex].Img[0];
end;

function TCrackShapeScene.Report: string;
begin
  Result := FLines.Text;
end;

function TCrackShapeScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.