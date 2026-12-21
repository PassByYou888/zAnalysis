{ ******************************************************************************** }
{ * Z.Industry.Corrugated : flute geometry of a corrugated board cross section.  * }
{ *                                                                              * }
{ * The problem, stated the way the box plant states it: edge crush strength is  * }
{ * set by the flute height and the flute pitch. Neither shows on a flat sheet,  * }
{ * and both leave quietly when the corrugating rolls wear - the sheet still     * }
{ * looks like board while it no longer carries a stack.                        * }
{ *                                                                              * }
{ * The picture is a cross section: bright paper, dark air. Per column the       * }
{ * flute paper is the bright run between the two air pockets. We follow that    * }
{ * run from column to column (nearest centre wins, the liners are far away),    * }
{ * which gives the paper centre line y(x) and the paper thickness.              * }
{ *                                                                              * }
{ * Then:                                                                        * }
{ *   1. pitch            autocorrelation of y(x), lags 20..300 px;              * }
{ *   2. flute height     2 x fitted sine amplitude plus the paper thickness;    * }
{ *   3. regularity       1 - (fit residual / fitted amplitude);                 * }
{ *   4. flute count      width divided by the pitch.                            * }
{ *                                                                              * }
{ * Deliberate limits: pixels only, millimetres need a scale in the frame; the   * }
{ * crush index is a model, not a physical test.                                * }
{ ******************************************************************************** }

unit Z.Industry.Corrugated;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Core, Z.PascalStrings,
  Z.Industry.Inspect, Z.Industry.RebarEnds;

const
  CgDarkThr = 0.30;        { below this the pixel is air, not paper }
  CgPaperThr = 0.50;       { above this the pixel is paper }
  CgMinRunPx = 3;          { a bright run shorter than this is a fibre, not paper }
  CgMinPitchPx = 20;
  CgMaxPitchPx = 300;
  CgSineIdeal = 0.50;      { height / pitch of a clean single wall flute }
  CgJumpPx = 14;           { how far the tracked centre may move in one column }
  CgLinerDarkFrac = 0.45;  { a row darker than this is not liner }
  CgLinerMinPx = 4;
  CgSmoothHalf = 3;      { air share is smoothed over 7 columns }
  CgBondGapPx = 22;      { two bond lines are never closer than this }
  CgBondDepth = 0.55;    { a bond dip must be this far below the mean }
  CgCrestMinPx = 6;       { a crest narrower than this is a stray column }
  CgCrushLimit = 0.60;    { below this share of the gap the flute is crushed }        { a liner band thinner than this is noise }

type
  TCgVec = array of Double;

  TCorrFlute = record
    Width: Integer;
    BandH: Integer;
    PitchPx: Double;
    ZonePeriodPx: Double;    { half the pitch: one bond line to the next }
    FluteHeightPx: Double;
    PaperThickPx: Double;
    FluteCount: Double;
    HeightPitch: Double;
    AmplitudePx: Double;
    Regularity: Double;
    Travel: Double;            { share of the clear gap the paper uses }
    DarkFrac: Double;
    LostColumns: Integer;      { columns where no run could be followed }
    CrestCount: Integer;       { crest clusters: paper bonded to a liner }
    LinerTopRow: Integer;      { last row of the upper liner }
    LinerBotRow: Integer;      { first row of the lower liner }
    RunTop: array of Integer;  { tracked bright run, first row }
    RunBot: array of Integer;  { tracked bright run, last row }
    CenterRow: array of Double;{ tracked run centre }
    Found: Boolean;
  end;

{ Reads the gray8 file and returns the normalised 0..1 image. }
function CgLoad(const FileName: string; out W, H: Integer): TInImage;

{ Copies columns X0..X1 of the image; used to read the same section twice from
  two places, which is how a gauge repeatability check is done on the floor. }
function CgSubImage(const Img: TInImage; const X0, X1: Integer): TInImage;

{ Full flute geometry of one band that contains exactly one flute layer. }
function CgFluteOf(const Img: TInImage): TCorrFlute;

{ Autocorrelation pitch of a signal, searched between the two lag bounds. }
function CgPitchOf(const Sig: array of Double; const MinLag,
  MaxLag: Integer; out Amplitude: Double): Double;

{ Two parameter sinusoid fit at the given period; returns the residual RMS. }
function CgFitResidual(const Sig: array of Double; const PeriodPx: Double;
  out Amplitude: Double): Double;

{ The demo's wording: what the geometry says about the flute. }
function CgVerdict(const Flute: TCorrFlute): string;

{ Model, labelled as a model: a flute whose height sits x per cent below the
  sine it should be loses roughly the same share of edge crush strength. }
function CgCrushIndex(const Flute: TCorrFlute): Double;

{ Median of a value list; 0 for an empty list. }
function CgMedianOf(const V: array of Double): Double;

{ P-th percentile of a value list, P in 0..1; 0 for an empty list. }
function CgPercentile(const V: array of Double; const P: Double): Double;

implementation

function CgSortVec(const V: array of Double): TCgVec;
var
  I, J: Integer;
  T: Double;
begin
  SetLength(Result, Length(V));
  for I := 0 to High(V) do
    Result[I] := V[I];
  for I := 0 to High(Result) do
    for J := I + 1 to High(Result) do
      if Result[J] < Result[I] then
        begin
          T := Result[I];
          Result[I] := Result[J];
          Result[J] := T;
        end;
end;

function CgPercentile(const V: array of Double; const P: Double): Double;
var
  Buf: TCgVec;
  Idx: Double;
begin
  Result := 0;
  if Length(V) = 0 then
    Exit;
  Buf := CgSortVec(V);
  Idx := (Length(Buf) - 1) * P;
  if Idx < 0 then
    Idx := 0;
  if Idx > High(Buf) then
    Idx := High(Buf);
  Result := Buf[Trunc(Idx)];
end;
function CgMedianOf(const V: array of Double): Double;
var
  Buf: TCgVec;
  I, J: Integer;
  T: Double;
begin
  Result := 0;
  if Length(V) = 0 then
    Exit;
  SetLength(Buf, Length(V));
  for I := 0 to High(V) do
    Buf[I] := V[I];
  for I := 0 to High(Buf) do
    for J := I + 1 to High(Buf) do
      if Buf[J] < Buf[I] then
        begin
          T := Buf[I];
          Buf[I] := Buf[J];
          Buf[J] := T;
        end;
  if Odd(Length(Buf)) then
    Result := Buf[Length(Buf) div 2]
  else
    Result := (Buf[Length(Buf) div 2 - 1] + Buf[Length(Buf) div 2]) / 2;
end;

function CgLoad(const FileName: string; out W, H: Integer): TInImage;
begin
  Result := ReLoadGray8(FileName, W, H);
end;

function CgSubImage(const Img: TInImage; const X0, X1: Integer): TInImage;
var
  X, Y, W: Integer;
begin
  Result := InImageMake(Max(1, X1 - X0 + 1), Img.Height);
  if not Result.Valid then
    Exit;
  W := Result.Width;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to W - 1 do
      if (X0 + X >= 0) and (X0 + X < Img.Width) then
        Result.Data[Y * W + X] := Img.Data[Y * Img.Width + X0 + X]
      else
        Result.Data[Y * W + X] := 0;
end;

function CgPitchOf(const Sig: array of Double; const MinLag,
  MaxLag: Integer; out Amplitude: Double): Double;
var
  Lag, N, I: Integer;
  Mean, Best, C, Total: Double;
begin
  Result := 0;
  Amplitude := 0;
  N := Length(Sig);
  if N < 8 then
    Exit;
  Mean := 0;
  for I := 0 to N - 1 do
    Mean := Mean + Sig[I];
  Mean := Mean / N;
  Best := -1e30;
  for Lag := Max(3, MinLag) to Min(MaxLag, N div 2) do
    begin
      C := 0;
      for I := 0 to N - Lag - 1 do
        C := C + (Sig[I] - Mean) * (Sig[I + Lag] - Mean);
      if C > Best then
        begin
          Best := C;
          Result := Lag;
        end;
    end;
  if Result > 0 then
    begin
      Total := 0;
      for I := 0 to N - 1 do
        Total := Total + (Sig[I] - Mean) * (Sig[I] - Mean);
      if Total > 0 then
        Amplitude := Sqrt(2 * Total / N)
      else
        Amplitude := 0;
    end;
end;

function CgFitResidual(const Sig: array of Double; const PeriodPx: Double;
  out Amplitude: Double): Double;
var
  I, N: Integer;
  Mean, W, SS, CC, A, B, R, Res: Double;
begin
  Result := 0;
  Amplitude := 0;
  N := Length(Sig);
  if (N = 0) or (PeriodPx <= 0) then
    Exit;
  Mean := 0;
  for I := 0 to N - 1 do
    Mean := Mean + Sig[I];
  Mean := Mean / N;
  W := 2 * Pi / PeriodPx;
  SS := 0;
  CC := 0;
  for I := 0 to N - 1 do
    begin
      SS := SS + Sin(W * I) * (Sig[I] - Mean);
      CC := CC + Cos(W * I) * (Sig[I] - Mean);
    end;
  A := 2 * SS / N;
  B := 2 * CC / N;
  Amplitude := Sqrt(A * A + B * B) / 2;
  Res := 0;
  for I := 0 to N - 1 do
    begin
      R := (Sig[I] - Mean) - (A * Sin(W * I) + B * Cos(W * I));
      Res := Res + R * R;
    end;
  Result := Sqrt(Res / N);
end;

{ One column: every bright run, and the index of the middle one. }
procedure CgRunsOfColumn(const Img: TInImage; const X: Integer;
  var Top, Bot: array of Integer; var Count: Integer; var MidIndex: Integer);
var
  Y, Start: Integer;
  InRun: Boolean;
begin
  Count := 0;
  MidIndex := -1;
  Start := 0;
  InRun := False;
  for Y := 0 to Img.Height - 1 do
    begin
      if Img.Data[Y * Img.Width + X] > CgPaperThr then
        begin
          if not InRun then
            begin
              InRun := True;
              Start := Y;
            end;
        end
      else if InRun then
        begin
          InRun := False;
          if (Y - Start) >= CgMinRunPx then
            begin
              Top[Count] := Start;
              Bot[Count] := Y - 1;
              Inc(Count);
            end;
        end;
    end;
  if InRun and ((Img.Height - Start) >= CgMinRunPx) then
    begin
      Top[Count] := Start;
      Bot[Count] := Img.Height - 1;
      Inc(Count);
    end;
  if Count > 0 then
    MidIndex := Count div 2;
end;

function CgFluteOf(const Img: TInImage): TCorrFlute;
var
  X, Y, I, Cnt, N, DarkCount, Pick, RunS, BandStart, BandCount, CrestCount: Integer;
  BondCount: Integer;
  RunTop, RunBot: array of Integer;
  Center, Thick, RowDark, Track, Sm, Spacings: TCgVec;
  BondPos: array of Integer;
  Mean, Dev, Sum: Double;
  IsMin: Boolean;
  BandTop, BandBot: array [0 .. 3] of Integer;
  PitchAmp, Prev, D, Best, ZonePeriod, ExpectedPitch: Double;
  TopLinerBot, BotLinerTop: Integer;
  InBand, Got: Boolean;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Width := Img.Width;
  Result.BandH := Img.Height;
  SetLength(Result.RunTop, Img.Width);
  SetLength(Result.RunBot, Img.Width);
  SetLength(Result.CenterRow, Img.Width);
  SetLength(Center, Img.Width);
  SetLength(Thick, Img.Width);
  SetLength(RunTop, Img.Height);
  SetLength(RunBot, Img.Height);

  DarkCount := 0;
  for Y := 0 to Img.Height - 1 do
    for X := 0 to Img.Width - 1 do
      if Img.Data[Y * Img.Width + X] < CgDarkThr then
        Inc(DarkCount);

  { Row profile: the two liner sheets are the rows that stay bright across the
    whole width, the flute layer is the dark gap between them. }
  SetLength(RowDark, Img.Width);
  BandStart := 0;
  BandCount := 0;
  InBand := False;
  for Y := 0 to Img.Height - 1 do
    begin
      Cnt := 0;
      for X := 0 to Img.Width - 1 do
        if Img.Data[Y * Img.Width + X] < CgDarkThr then
          Inc(Cnt);
      RowDark[Y] := Cnt / Img.Width;
      if RowDark[Y] < CgLinerDarkFrac then
        begin
          if not InBand then
            begin
              InBand := True;
              BandStart := Y;
            end;
        end
      else if InBand then
        begin
          InBand := False;
          if (Y - BandStart) >= CgLinerMinPx then
            begin
              if BandCount < 2 then
                begin
                  BandTop[BandCount] := BandStart;
                  BandBot[BandCount] := Y - 1;
                end;
              Inc(BandCount);
            end;
        end;
    end;
  if InBand and ((Img.Height - BandStart) >= CgLinerMinPx) then
    begin
      if BandCount < 2 then
        begin
          BandTop[BandCount] := BandStart;
          BandBot[BandCount] := Img.Height - 1;
        end;
      Inc(BandCount);
    end;
  if BandCount < 2 then
    Exit;

  TopLinerBot := BandBot[0];
  BotLinerTop := BandTop[1];
  if BotLinerTop - TopLinerBot < 10 then
    Exit;

  { the flute paper lives inside that gap; follow the bright run nearest to the
    previous column, which is the same sheet of paper until the crest where it
    merges with the liner }
  Prev := -1;
  Got := False;
  Result.LostColumns := 0;
  for X := 0 to Img.Width - 1 do
    begin
      Cnt := 0;
      Y := TopLinerBot + 1;
      while Y <= BotLinerTop - 1 do
        begin
          if Img.Data[Y * Img.Width + X] > CgPaperThr then
            begin
              RunS := Y;
              while (Y + 1 <= BotLinerTop - 1) and
                (Img.Data[(Y + 1) * Img.Width + X] > CgPaperThr) do
                Inc(Y);
              if (Y - RunS + 1) >= CgMinRunPx then
                begin
                  RunTop[Cnt] := RunS;
                  RunBot[Cnt] := Y;
                  Inc(Cnt);
                end;
            end;
          Inc(Y);
        end;
      if (X mod 100) = 0 then
      Result.RunTop[X] := -1;
      Result.RunBot[X] := -1;
      Center[X] := -1;
      Thick[X] := 0;
      if Cnt = 0 then
        begin
          Inc(Result.LostColumns);
          Continue;
        end;
      Pick := 0;
      Best := 1e30;
      for I := 0 to Cnt - 1 do
        if not Got then
          begin
            Pick := I;
            Best := -(RunBot[I] - RunTop[I]);
          end
        else
          begin
            D := Abs((RunTop[I] + RunBot[I]) / 2 - Prev);
            if D < Best then
              begin
                Best := D;
                Pick := I;
              end;
          end;
      if Got and (Best > CgJumpPx) then
        begin
          Inc(Result.LostColumns);
          Continue;
        end;
      Got := True;
      Prev := (RunTop[Pick] + RunBot[Pick]) / 2;
      Result.RunTop[X] := RunTop[Pick];
      Result.RunBot[X] := RunBot[Pick];
      Center[X] := Prev;
      Thick[X] := RunBot[Pick] - RunTop[Pick] + 1;
    end;

  if not Got then
    Exit;
  Result.LinerTopRow := TopLinerBot;
  Result.LinerBotRow := BotLinerTop;
  Result.FluteHeightPx := BotLinerTop - TopLinerBot;

  if (Img.Width - Result.LostColumns) < 8 then
    Exit;

  { the pitch comes from the air, not from the paper: inside the flute layer the
    dark share per column dips exactly where the flute paper touches a liner,
    once per pitch, and that dip survives blur, dust and a broken bright run }
  for X := 0 to Img.Width - 1 do
    begin
      Cnt := 0;
      for Y := TopLinerBot + 1 to BotLinerTop - 1 do
        if Img.Data[Y * Img.Width + X] < CgDarkThr then
          Inc(Cnt);
      RowDark[X] := Cnt / (BotLinerTop - TopLinerBot - 1);
    end;

  { Bond lines: where the flute paper touches a liner the air share drops. One
    bond per half pitch (up, down, up, down...). Read them as local minima of a
    smoothed air-share curve, separated by at least CgBondGapPx, and let the
    spacing give the pitch: the median bond spacing is half a pitch. }
  SetLength(Sm, Img.Width);
  for X := 0 to Img.Width - 1 do
    begin
      Sum := 0;
      Cnt := 0;
      for I := -CgSmoothHalf to CgSmoothHalf do
        if (X + I >= 0) and (X + I < Img.Width) then
          begin
            Sum := Sum + RowDark[X + I];
            Inc(Cnt);
          end;
      Sm[X] := Sum / Cnt;
    end;
  Mean := 0;
  for X := 0 to Img.Width - 1 do
    Mean := Mean + Sm[X];
  Mean := Mean / Img.Width;
  Dev := 0;
  for X := 0 to Img.Width - 1 do
    Dev := Dev + Sqr(Sm[X] - Mean);
  Dev := Sqrt(Dev / Img.Width);

  BondCount := 0;
  SetLength(BondPos, Img.Width);
  for X := CgBondGapPx to Img.Width - CgBondGapPx - 1 do
    if Sm[X] < Mean - CgBondDepth * Dev then
      begin
        IsMin := True;
        for I := X - CgBondGapPx to X + CgBondGapPx do
          if (I <> X) and (Sm[I] < Sm[X]) then
            begin
              IsMin := False;
              Break;
            end;
        if IsMin then
          begin
            if (BondCount > 0) and (X - BondPos[BondCount - 1] < CgBondGapPx) then
              { keep the deeper of the two }
              begin
                if Sm[X] < Sm[BondPos[BondCount - 1]] then
                  BondPos[BondCount - 1] := X;
              end
            else
              begin
                BondPos[BondCount] := X;
                Inc(BondCount);
              end;
          end;
      end;

  SetLength(Spacings, 0);
  for I := 1 to BondCount - 1 do
    begin
      SetLength(Spacings, Length(Spacings) + 1);
      Spacings[High(Spacings)] := BondPos[I] - BondPos[I - 1];
    end;
  if Length(Spacings) >= 2 then
    ExpectedPitch := 2 * CgMedianOf(Spacings)
  else
    ExpectedPitch := 0;

  { refine with the correlation, but only inside a quarter of the geometric
    estimate: a two-flute lag can be strong enough to pose as the pitch }
  if ExpectedPitch > 0 then
    ZonePeriod := CgPitchOf(RowDark, Round(ExpectedPitch * 0.75),
      Round(ExpectedPitch * 1.25), PitchAmp)
  else
    ZonePeriod := 0;
  if ZonePeriod <= 0 then
    begin
      if ExpectedPitch > 0 then
        ZonePeriod := ExpectedPitch
      else if BondCount >= 2 then
        ZonePeriod := (BondPos[BondCount - 1] - BondPos[0]) / (BondCount - 1)
      else
        Exit;
    end;
  Result.PitchPx := ZonePeriod;
  Result.ZonePeriodPx := ZonePeriod / 2;
  Result.CrestCount := BondCount;

  { the tracked paper centre line: its usable span is the corrugation travel }
  Cnt := 0;
  SetLength(Track, 0);
  for X := 0 to Img.Width - 1 do
    if Center[X] >= 0 then
      begin
        SetLength(Track, Cnt + 1);
        Track[Cnt] := Center[X];
        Inc(Cnt);
      end;
  if Cnt < 8 then
    Exit;
  Result.AmplitudePx := CgPercentile(Track, 0.90) - CgPercentile(Track, 0.10);
  Result.PaperThickPx := CgMedianOf(Thick);
  Result.FluteCount := Img.Width / Result.PitchPx;
  Result.HeightPitch := Result.FluteHeightPx / Result.PitchPx;

  { Travel: how much of the clear gap the paper centre line actually uses. A
    healthy flute runs liner to liner; a crushed one only covers a fraction. }
  if Result.FluteHeightPx > Result.PaperThickPx then
    Result.Travel := Result.AmplitudePx /
      (Result.FluteHeightPx - Result.PaperThickPx)
  else
    Result.Travel := 0;
  if Result.Travel < 0 then
    Result.Travel := 0;
  if Result.Travel > 1 then
    Result.Travel := 1;

  { Regularity: the bond count and the pitch must tell the same story. If the
    flute is crushed the bonds merge and the two readings drift apart. }
  if Result.FluteCount > 0 then
    Result.Regularity := 1 - Abs(BondCount / 2 - Result.FluteCount) /
      Result.FluteCount
  else
    Result.Regularity := 0;
  if Result.Regularity < 0 then
    Result.Regularity := 0;
  if Result.Regularity > 1 then
    Result.Regularity := 1;

  for X := 0 to Img.Width - 1 do
    Result.CenterRow[X] := Center[X];
  if Img.Width * Img.Height > 0 then
    Result.DarkFrac := DarkCount / (Img.Width * Img.Height);
  Result.Found := True;
end;

function CgVerdict(const Flute: TCorrFlute): string;
begin
  if not Flute.Found then
    begin
      Result := '楞层没找到';
      Exit;
    end;
  if Flute.Regularity < CgCrushLimit then
    Result := '塌楞（波形压扁，堆码危险）'
  else if Flute.HeightPitch < 0.30 then
    Result := '楞高不足（薄楞）'
  else if Flute.HeightPitch > 0.75 then
    Result := '楞高超高（纸被拉薄）'
  else
    Result := '楞型规整';
end;

function CgCrushIndex(const Flute: TCorrFlute): Double;
begin
  if Flute.PitchPx <= 0 then
    Result := 0
  else
    Result := Flute.HeightPitch / CgSineIdeal;
end;

end.













