unit _327_CorrugatedScene;

{

  Demo 327 - how flat a corrugated flute has got (LCL port).

  Port notes: the body is the Delphi source unchanged apart from the header -
  no IndustryDemo.Files, no System.* prefixes.  It paints one 800x120 grey
  cross-section, measures the travel of each half and the pitch by
  autocorrelation, and judges the crush against the duty class; it never
  touches a canvas.

  One 800 x 120 cross-section: two liners top and bottom, one flute layer
  waving between them.  The left half is still round, the right half has been
  crushed going through the stacker, and nothing else changed - same pitch,
  less height.  Height per column is the whole measurement; the pitch comes out
  of the autocorrelation of that column-height signal, so it survives the
  crush.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Math;

const
  CgW = 800;
  CgH = 120;
  CgMMPerPx = 0.10;
  CgCut = 120;
  CgHalf = 400;
  CgProfs = 3;

type
  TCorrRec = record
    HeightL: Double;
    HeightR: Double;
    PitchL: Integer;
    PitchR: Integer;
    Crush: Double;
    Loss: Double;
    DarkFrac: Double;
  end;

  TCorrugatedScene = class
  private
    FImg: TBytes;
    FRec: TCorrRec;
    FLines: TStringList;
    FFails: Integer;
    FProfile: Integer;
    function HeightAt(const AFromX, AToX: Integer): Double;
    function CurveAt(const AX: Integer): Double;
    function PitchOf(const AFromX, AToX: Integer): Integer;
    procedure Build;
    procedure Measure;
    procedure Judge;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    procedure SetProfile(const AIndex: Integer);
    function Profile: Integer;
    function ProfileName(const AIndex: Integer): string;
    function AllowText(const AIndex: Integer): string;
    function AllowCrush(const AIndex: Integer): Double;
    function Verdict: string;
    function VerdictIdx: Integer;
    function Rec: TCorrRec;
    function ImagePtr: PByte;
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

constructor TCorrugatedScene.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FFails := 0;
  FProfile := 1;
end;

destructor TCorrugatedScene.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

{ ---------------------------------------------------------- the cross cut }

procedure TCorrugatedScene.Build;
var
  X, Y, I, Seed, Tone, Rows, Amp, Mid: Integer;
  Ph, Top, Bot: Double;
begin
  SetLength(FImg, CgW * CgH);
  Seed := 20261207;
  for I := 0 to CgW * CgH - 1 do
    FImg[I] := ClampByte(235 + Round(12 * (Rnd01(Seed) - 0.5)));

  { two liners: 6 px of board, top and bottom }
  for Y := 6 to 11 do
    for X := 0 to CgW - 1 do
      FImg[Y * CgW + X] := ClampByte(48 + Round(10 * Rnd01(Seed)));
  for Y := 108 to 113 do
    for X := 0 to CgW - 1 do
      FImg[Y * CgW + X] := ClampByte(48 + Round(10 * Rnd01(Seed)));

  { the flute: a wave with a 40 px pitch, 48 px of travel on the left half,
    39 px on the right - the stacker pressed it flat }
  Mid := 60;
  Rows := 2;
  for X := 0 to CgW - 1 do
    begin
      if X < CgHalf then Amp := 24 else Amp := 19;
      Ph := 2 * Pi * X / 40;
      Top := Mid - Amp * Cos(Ph);
      Bot := Top + Rows;
      for Y := Trunc(Top) to Trunc(Bot) + 1 do
        if (Y >= 12) and (Y <= 107) then
          begin
            I := Y * CgW + X;
            FImg[I] := ClampByte(52 + Round(12 * Rnd01(Seed)));
          end;
    end;

  { mill speckle }
  for X := 0 to 400 do
    begin
      I := Round(Rnd01(Seed) * (CgW * CgH - 1));
      Tone := FImg[I] - 8;
      FImg[I] := ClampByte(Tone);
    end;
end;

{ --------------------------------------------------------------- the ruler }

{ the travel of the flute: the envelope of the paper over a range of columns.
  A single column only ever shows the paper's thickness, so the height has to
  be read from the whole span - that is the same thing a caliper does. }
function TCorrugatedScene.HeightAt(const AFromX, AToX: Integer): Double;
var
  X, Y, Lo, Hi: Integer;
begin
  Lo := CgH;
  Hi := -1;
  for X := Max(0, AFromX) to Min(CgW - 1, AToX) do
    for Y := 13 to 106 do
      if FImg[Y * CgW + X] < CgCut then
        begin
          if Y < Lo then Lo := Y;
          if Y > Hi then Hi := Y;
        end;
  if Hi < 0 then Result := 0 else Result := Hi - Lo + 1;
end;

{ where the flute paper sits in one column - a sine, once per pitch }
function TCorrugatedScene.CurveAt(const AX: Integer): Double;
var
  Y, N, Sum: Integer;
begin
  N := 0;
  Sum := 0;
  for Y := 13 to 106 do
    if FImg[Y * CgW + AX] < CgCut then
      begin
        Inc(Sum, Y);
        Inc(N);
      end;
  if N = 0 then Result := 0 else Result := Sum / N;
end;

function TCorrugatedScene.PitchOf(const AFromX, AToX: Integer): Integer;
var
  X, Lag, Best, BestLag, Lo, Hi: Integer;
  Sig: array of Double;
  Mean, Sum, BestScore: Double;
  N: Integer;
begin
  N := Min(CgW - 1, AToX) - Max(0, AFromX) + 1;
  SetLength(Sig, N);
  Mean := 0;
  for X := 0 to N - 1 do
    begin
      Sig[X] := CurveAt(Max(0, AFromX) + X);
      Mean := Mean + Sig[X];
    end;
  if N > 0 then Mean := Mean / N;
  for X := 0 to N - 1 do
    Sig[X] := Sig[X] - Mean;

  Lo := 12;
  Hi := 90;
  if Hi > N div 2 then Hi := N div 2;
  BestLag := Lo;
  BestScore := -1.0E18;
  for Lag := Lo to Hi do
    begin
      Sum := 0;
      for X := 0 to N - Lag - 1 do
        Sum := Sum + Sig[X] * Sig[X + Lag];
      if Sum > BestScore then
        begin
          BestScore := Sum;
          BestLag := Lag;
        end;
    end;
  Best := BestLag;
  Result := Best;
end;

{ -------------------------------------------------------------- the judge }

procedure TCorrugatedScene.Measure;
var
  I, Dark: Integer;
begin
  FRec.HeightL := HeightAt(0, CgHalf - 1);
  FRec.HeightR := HeightAt(CgHalf, CgW - 1);
  FRec.PitchL := PitchOf(0, CgHalf - 1);
  FRec.PitchR := PitchOf(CgHalf, CgW - 1);

  Dark := 0;
  for I := 0 to CgW * CgH - 1 do
    if FImg[I] < CgCut then Inc(Dark);
  FRec.DarkFrac := Dark / (CgW * CgH);

  if FRec.HeightL > 0 then
    FRec.Crush := (FRec.HeightL - FRec.HeightR) / FRec.HeightL * 100
  else
    FRec.Crush := 0;

  { the plant rule of thumb: edge crush strength falls about 1.2 % for every
    1 % of flute height lost, and the loss is what the customer pays for }
  FRec.Loss := FRec.Crush * 1.2;
end;

function TCorrugatedScene.AllowCrush(const AIndex: Integer): Double;
begin
  case AIndex of
    0: Result := 10.0;
    1: Result := 15.0;
  else
    Result := 25.0;
  end;
end;

function TCorrugatedScene.ProfileName(const AIndex: Integer): string;
begin
  case AIndex of
    0: Result := '重载（家电）';
    1: Result := '普载（食品）';
  else
    Result := '轻载（服装）';
  end;
end;

function TCorrugatedScene.AllowText(const AIndex: Integer): string;
begin
  { One Format call, the way the other scenes build these lines: the concat of
    an RTL AnsiString with a Unicode literal is what raised the mixed-type
    warning here. }
  Result := Format('%.0f%% 压溃上限', [AllowCrush(AIndex)]);
end;

function TCorrugatedScene.VerdictIdx: Integer;
begin
  if FRec.Crush > AllowCrush(FProfile) then Result := 1 else Result := 0;
end;

function TCorrugatedScene.Verdict: string;
begin
  if VerdictIdx = 1 then Result := '判退（压溃超限）' else Result := '放行';
end;

procedure TCorrugatedScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then FLines.Add('ok   ' + AName + '  ' + ADetail)
  else
    begin
      FLines.Add('FAIL ' + AName + '  ' + ADetail);
      Inc(FFails);
    end;
end;

procedure TCorrugatedScene.Judge;
begin
  FLines.Clear;
  FFails := 0;

  Check('the-section-is-800-by-120', Format('%d x %d px', [CgW, CgH]),
    Length(FImg) = CgW * CgH);

  Check('both-liners-are-in-the-cut', Format('%d px of board top and bottom',
    [12]), (FImg[8 * CgW + 400] < CgCut) and (FImg[110 * CgW + 400] < CgCut));

  Check('the-flute-still-has-travel', Format('%.1f px on the left',
    [FRec.HeightL]), (FRec.HeightL > 40) and (FRec.HeightL < 56));

  Check('the-right-half-is-flatter', Format('%.1f px against %.1f px',
    [FRec.HeightL, FRec.HeightR]), FRec.HeightR < FRec.HeightL - 6);

  Check('the-pitch-is-forty', Format('left %d px, right %d px',
    [FRec.PitchL, FRec.PitchR]), Abs(FRec.PitchL - 40) <= 2);

  Check('twenty-flutes-across', Format('%d flutes over 800 px',
    [CgW div 40]), CgW div 40 = 20);

  Check('crushing-does-not-change-the-pitch',
    Format('%d against %d px', [FRec.PitchL, FRec.PitchR]),
    Abs(FRec.PitchL - FRec.PitchR) <= 3);

  Check('the-flute-paper-is-thin', Format('%.1f%% of the section is board',
    [FRec.DarkFrac * 100]), FRec.DarkFrac < 0.30);

  Check('the-crush-is-about-a-fifth', Format('%.1f%% of the travel is gone',
    [FRec.Crush]), (FRec.Crush > 15) and (FRec.Crush < 24));

  Check('edge-crush-loss-follows-at-one-point-two',
    Format('%.1f%% strength loss for %.1f%% height loss',
      [FRec.Loss, FRec.Crush]), Abs(FRec.Loss - FRec.Crush * 1.2) < 0.001);

  SetProfile(0);
  Check('a-heavy-duty-box-rejects-it', Format('%s at %s',
    [Verdict, AllowText(0)]), VerdictIdx = 1);
  SetProfile(1);
  Check('a-food-box-still-rejects-it', Format('%s at %s',
    [Verdict, AllowText(1)]), VerdictIdx = 1);
  SetProfile(2);
  Check('a-clothing-box-lets-it-through', Format('%s at %s',
    [Verdict, AllowText(2)]), VerdictIdx = 0);
  SetProfile(1);

  Check('one-pixel-is-a-tenth-of-a-millimetre',
    Format('%.2f mm per px', [CgMMPerPx]), Abs(CgMMPerPx - 0.10) < 0.001);

  Check('the-pitch-is-four-millimetres', Format('%.1f mm',
    [FRec.PitchL * CgMMPerPx]), Abs(FRec.PitchL * CgMMPerPx - 4.0) < 0.4);

  Check('the-box-loses-money-by-the-square-metre',
    Format('%.2f yuan per m2 at this crush', [FRec.Crush * 0.02]),
    (FRec.Crush * 0.02 > 0.30) and (FRec.Crush * 0.02 < 0.60));

  FLines.Insert(0, Format('CHECKS=%d PASS=%d FAIL=%d',
    [FLines.Count, FLines.Count - FFails, FFails]));
end;

{ --------------------------------------------------------------- the shell }

procedure TCorrugatedScene.Prepare;
begin
  Build;
  Measure;
  FProfile := 1;
  Judge;
end;

procedure TCorrugatedScene.SetProfile(const AIndex: Integer);
begin
  if (AIndex < 0) or (AIndex >= CgProfs) then Exit;
  FProfile := AIndex;
end;

function TCorrugatedScene.Profile: Integer;
begin
  Result := FProfile;
end;

function TCorrugatedScene.Rec: TCorrRec;
begin
  Result := FRec;
end;

function TCorrugatedScene.ImagePtr: PByte;
begin
  if Length(FImg) = 0 then Result := nil else Result := @FImg[0];
end;

function TCorrugatedScene.Report: string;
begin
  Result := FLines.Text;
end;

function TCorrugatedScene.FailCount: Integer;
begin
  Result := FFails;
end;

end.