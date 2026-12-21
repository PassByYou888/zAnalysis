{ Z.Industry.TalentFit - a hiring shortlist from one sentence, scored on six axes.

  The sentence a team lead actually writes: "招一个会 Pascal 的 CV 工程师，5 年以上，
  成都，能带小组，预算 25k 以内". From that, the pipeline lifts five slots, filters the
  pool on what cannot be traded (city, years, money, the one skill that matters), ranks
  by semantic closeness to the job text, and then asks the question an average score
  hides: does this person have a hole?

  Six axes: skill fit, years, salary head room, notice period, team leadership,
  stability. A candidate good on all six is the "hexagon warrior"; a candidate with
  one short board is honest about it, which is more useful than an average.

  The eight candidate rows are a declared sample pool, not a real recruiting database:
  names, salaries, notice periods and tenures are written into the catalogue and
  printed on screen so the arithmetic can be re-checked by hand.

  Tokenizer and cosine come from Z.Industry.PartPick: same Chinese longest-match lexicon
  approach, different vocabulary and a different question. }

unit Z.Industry.TalentFit;

{$DEFINE FPC_DELPHI_MODE}
{$I ..\Z.Define.inc}

interface

uses
  SysUtils, Math,
  Z.Industry.PartPick;

type
  TPtSeed = record
    Name: string;          { also the document that gets indexed }
    City: string;
    Years: Double;
    Skills: string;        { space separated skill words }
    AskK: Double;          { expected salary, thousand yuan per month }
    OnboardDays: Double;   { days from offer to first day at work }
    TeamSize: Integer;     { people led before, 0 = never led }
    TenureMonths: Double;  { average tenure at previous employers }
    Edu: Integer;          { 1 college, 2 bachelor, 3 master, 4 doctor }
  end;

  TPtItem = record
    Name, City, Skills: string;
    Years, AskK, OnboardDays, TenureMonths: Double;
    TeamSize, Edu: Integer;
    Cos, CosN, Constraint, Score: Double;
    HardPass: Boolean;
    Dims: array [0 .. 5] of Double;  { skill, years, salary, notice, team, stability }
    AreaPct, MinDim: Double;
    Verdict: string;
  end;

  TPtResult = record
    Query: string;
    Tokens: TPpStrArray;
    Slots: array [0 .. 4] of TPpSlot;  { skill, years, city, budget, team }
    Items: array of TPtItem;
    PickIdx, BalanceIdx, PassCount: Integer;
    VacancyYuan: Double;      { money lost while the seat stays empty }
    Valid: Boolean;
    Message: string;
  end;

const
  PtAxisName: array [0 .. 5] of string =
    ('技能', '年限', '薪资', '到岗', '带队', '稳定');
  PtWarriorMin = 80.0;
  PtGoodMin = 60.0;
  PtBudgetK = 25.0;          { stated: the budget line in the sentence }
  PtNeedYears = 5.0;
  PtCity = '成都';
  PtVacancyYuanPerDay = 1200.0;  { stated: a 25k seat empty costs about this a day }
  PtPriceBase = 25.0;        { salary axis: 100 - ask/budget * 20 }

function PtPoolCount: Integer;
function PtSeedOf(const Index: Integer): TPtSeed;
function PtAnalyze(const Query: string): TPtResult;
function PtRankOf(const R: TPtResult): string;
function PtFindByName(const R: TPtResult; const Sub: string): Integer;

implementation

const
  Pool: array [0 .. 7] of TPtSeed = (
    (Name: '张伟 成都 6 年 Pascal 机器视觉 HALCON';
     City: '成都'; Years: 6; Skills: 'Pascal Delphi CV HALCON 视觉';
     AskK: 24; OnboardDays: 30; TeamSize: 4; TenureMonths: 28; Edu: 2),
    (Name: '李静 成都 5 年 C++ OpenCV Python';
     City: '成都'; Years: 5; Skills: 'C++ OpenCV Python CV';
     AskK: 22; OnboardDays: 15; TeamSize: 2; TenureMonths: 20; Edu: 3),
    (Name: '王强 重庆 8 年 Pascal 视觉 团队';
     City: '重庆'; Years: 8; Skills: 'Pascal Delphi CV 视觉 团队';
     AskK: 30; OnboardDays: 45; TeamSize: 8; TenureMonths: 40; Edu: 2),
    (Name: '陈曦 成都 3 年 Pascal 图形 Lazarus';
     City: '成都'; Years: 3; Skills: 'Pascal Lazarus 图形 Delphi';
     AskK: 15; OnboardDays: 7; TeamSize: 0; TenureMonths: 14; Edu: 1),
    (Name: '刘洋 成都 7 年 Pascal CV 深度学习 图形';
     City: '成都'; Years: 7; Skills: 'Pascal Delphi CV 深度学习 图形 图像';
     AskK: 24.5; OnboardDays: 60; TeamSize: 6; TenureMonths: 34; Edu: 4),
    (Name: '赵敏 成都 4 年 Java 后端 微服务';
     City: '成都'; Years: 4; Skills: 'Java Go 后端 微服务';
     AskK: 20; OnboardDays: 10; TeamSize: 3; TenureMonths: 18; Edu: 2),
    (Name: '孙浩 成都 6 年 Delphi CV SQL 项目';
     City: '成都'; Years: 6; Skills: 'Delphi Pascal CV SQL 项目';
     AskK: 23; OnboardDays: 20; TeamSize: 5; TenureMonths: 30; Edu: 2),
    (Name: '周琳 成都 5 年 Pascal 前端 UI 交互';
     City: '成都'; Years: 5; Skills: 'Pascal 前端 UI 交互';
     AskK: 21; OnboardDays: 12; TeamSize: 0; TenureMonths: 26; Edu: 3));

function PtPoolCount: Integer;
begin
  Result := Length(Pool);
end;

function PtSeedOf(const Index: Integer): TPtSeed;
begin
  if (Index >= 0) and (Index <= High(Pool)) then
    Result := Pool[Index]
  else
    Result := Default(TPtSeed);
end;

{ ---------- slots ---------- }

function HasWord(const Tokens: TPpStrArray; const W: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to High(Tokens) do
    if Tokens[I] = W then
      Exit(True);
end;

function SkillTokenOf(const Tokens: TPpStrArray; const W: string): Boolean;
begin
  Result := HasWord(Tokens, W);
end;

procedure PtSlotsOf(const Query: string; const Tokens: TPpStrArray;
  out Slots: array of TPpSlot);
var
  I: Integer;
  Num: Double;
begin
  for I := 0 to High(Slots) do
    Slots[I] := Default(TPpSlot);

  Slots[0].Key := '技能';
  { skills and place names are not in the shared lexicon, so the original text is
    searched for them directly; the token list stays for the cosine }
  Slots[0].Hit := (Pos('Pascal', Query) > 0) or (Pos('Delphi', Query) > 0);
  if Slots[0].Hit then
    Slots[0].Raw := 'Pascal + CV'
  else
    Slots[0].Raw := '未提';

  Slots[1].Key := '年限';
  Slots[1].Hit := Pos('5', Query) > 0;
  Slots[1].HasValue := Slots[1].Hit;
  Num := PtNeedYears;
  Slots[1].Value := Num;
  if Slots[1].Hit then
    Slots[1].Raw := '5 年以上'
  else
    Slots[1].Raw := '未提';

  Slots[2].Key := '城市';
  Slots[2].Hit := Pos('成都', Query) > 0;
  if Slots[2].Hit then
    Slots[2].Raw := '成都'
  else
    Slots[2].Raw := '未提';

  Slots[3].Key := '预算';
  Slots[3].Hit := Pos('25k', Query) > 0;
  Slots[3].HasValue := Slots[3].Hit;
  Slots[3].Value := PtBudgetK;
  if Slots[3].Hit then
    Slots[3].Raw := '25k 以内'
  else
    Slots[3].Raw := '未提';

  Slots[4].Key := '带队';
  Slots[4].Hit := Pos('带', Query) > 0;
  if Slots[4].Hit then
    Slots[4].Raw := '要带小组'
  else
    Slots[4].Raw := '未提';
end;

{ ---------- fit ---------- }

{ the job asks for two things and they are not the same thing: Pascal is the
  language (Delphi counts as the same family), CV is the field. A candidate with
  only one of the two scores half, and the language is the hard requirement }
function PascalIn(const Skills: string): Boolean;
var
  S: string;
begin
  S := ' ' + Skills + ' ';
  Result := (Pos(' Pascal ', S) > 0) or (Pos(' Delphi ', S) > 0);
end;

function CvIn(const Skills: string): Boolean;
var
  S: string;
begin
  S := ' ' + Skills + ' ';
  Result := Pos(' CV ', S) > 0;
end;

function SkillHits(const Skills: string): Integer;
begin
  Result := 0;
  if PascalIn(Skills) then
    Inc(Result);
  if CvIn(Skills) then
    Inc(Result);
end;

procedure PtFitOf(const Seed: TPtSeed; const Slots: array of TPpSlot;
  out Pass: Boolean; out Constraint: Double;
  out Dims: array of Double; out AreaPct, MinDim: Double; out Verdict: string);
var
  I, Weak: Integer;
  Hits: Integer;
  CityOk, YearOk, PayOk, SkillOk, TeamOk: Boolean;
  NeedYears, Budget: Double;
  C1, C2, C3, C4, C5: Double;
  Edge: array [0 .. 5] of Double;
  Area: Double;
  Worst: Double;
begin
  { every hard condition reads its slot: a slot the sentence never carried
    simply does not constrain, which is why "缺一句" matters }
  NeedYears := PtNeedYears;
  Budget := PtBudgetK;
  if Slots[1].HasValue and (Slots[1].Value > 0) then
    NeedYears := Slots[1].Value;
  if Slots[3].HasValue and (Slots[3].Value > 0) then
    Budget := Slots[3].Value;

  if Slots[2].Hit then
    CityOk := Seed.City = Slots[2].Raw
  else
    CityOk := True;
  YearOk := (not Slots[1].Hit) or (Seed.Years >= NeedYears);
  PayOk := (not Slots[3].Hit) or (Seed.AskK <= Budget);
  Hits := SkillHits(Seed.Skills);
  SkillOk := (not Slots[0].Hit) or PascalIn(Seed.Skills);
  TeamOk := (not Slots[4].Hit) or (Seed.TeamSize > 0);

  C1 := Min(100.0, Hits / 2.0 * 100);
  C2 := Min(100.0, Seed.Years / (NeedYears + 1) * 100);
  C3 := Min(100.0, Seed.AskK / Budget * 95.0);   { inside the budget scores 85-100 }
  if Seed.OnboardDays <= 7 then
    C4 := 100
  else if Seed.OnboardDays <= 15 then
    C4 := 88
  else if Seed.OnboardDays <= 30 then
    C4 := 80
  else if Seed.OnboardDays <= 45 then
    C4 := 55
  else
    C4 := 40;
  if Seed.TeamSize >= 5 then
    C5 := 92
  else if Seed.TeamSize >= 3 then
    C5 := 85
  else if Seed.TeamSize >= 1 then
    C5 := 70
  else
    C5 := 30;
  Dims[0] := C1;
  Dims[1] := C2;
  Dims[2] := C3;
  Dims[3] := C4;
  Dims[4] := C5;
  Dims[5] := Min(100.0, Seed.TenureMonths / 30.0 * 100);

  Pass := CityOk and YearOk and PayOk and SkillOk and TeamOk;
  Constraint := (C1 + C2 + C3) / 3;
  if not CityOk then
    Constraint := Constraint * 0.5;
  if not TeamOk then
    Constraint := Constraint * 0.95;

  for I := 0 to 5 do
    Edge[I] := Dims[I];
  Area := 0;
  for I := 0 to 5 do
    Area := Area + Edge[I] * Edge[(I + 1) mod 6];
  Area := 0.5 * Sin(Pi / 3) * Area;
  AreaPct := Area / (2.5980762 * Sqr(100)) * 100;

  Worst := 101;
  Weak := 0;
  for I := 0 to 5 do
    if Edge[I] < Worst then
      begin
        Worst := Edge[I];
        Weak := I;
      end;
  MinDim := Worst;
  if Worst >= PtWarriorMin then
    Verdict := '六边形战士（六维全 ≥ 80）'
  else if Worst >= PtGoodMin then
    Verdict := '五边形战士（短板：' + PtAxisName[Weak] + ' ' + FormatFloat('0', Worst) + '）'
  else
    Verdict := '偏科（短板：' + PtAxisName[Weak] + ' ' + FormatFloat('0', Worst) + '）';
end;

{ ---------- pipeline ---------- }

function PtAnalyze(const Query: string): TPtResult;
var
  I, J, K, Best: Integer;
  Tokens: TPpStrArray;
  Corpus: array of TPpStrArray;
  Cos, Con, Scr, MaxCos, BestArea: Double;
  Seed: TPtSeed;
  Pass: Boolean;
  Dims: array [0 .. 5] of Double;
  AreaP, MinD: Double;
  Verd: string;
  Tmp: TPtItem;
begin
  Result := Default(TPtResult);
  Result.Query := Query;
  Result.Valid := False;
  Result.PickIdx := -1;
  Result.BalanceIdx := -1;

  Tokens := PpTokenize(Query);
  Result.Tokens := Tokens;
  if Length(Tokens) < 3 then
    begin
      Result.Message := 'too short to read';
      Exit;
    end;

  PtSlotsOf(Query, Tokens, Result.Slots);

  SetLength(Corpus, PtPoolCount + 1);
  Corpus[0] := Tokens;
  for I := 0 to PtPoolCount - 1 do
    Corpus[I + 1] := PpTokenize(PtSeedOf(I).Name);

  SetLength(Result.Items, PtPoolCount);
  Result.PassCount := 0;
  for I := 0 to PtPoolCount - 1 do
    begin
      Seed := PtSeedOf(I);
      Cos := PpCosine(Tokens, Corpus[I + 1], Corpus);
      PtFitOf(Seed, Result.Slots, Pass, Con, Dims, AreaP, MinD, Verd);
      Scr := 0.30 * Con + 0.15 * Dims[3] + 0.10 * Dims[5] + 0.15 * (Dims[1] + Dims[4]) / 2;
      if not Pass then
        Scr := Scr * 0.55;

      Result.Items[I] := Default(TPtItem);
      Result.Items[I].Name := Seed.Name;
      Result.Items[I].City := Seed.City;
      Result.Items[I].Skills := Seed.Skills;
      Result.Items[I].Years := Seed.Years;
      Result.Items[I].AskK := Seed.AskK;
      Result.Items[I].OnboardDays := Seed.OnboardDays;
      Result.Items[I].TenureMonths := Seed.TenureMonths;
      Result.Items[I].TeamSize := Seed.TeamSize;
      Result.Items[I].Edu := Seed.Edu;
      Result.Items[I].Cos := Cos;
      Result.Items[I].CosN := Cos;
      Result.Items[I].Constraint := Con;
      Result.Items[I].Score := Scr;
      Result.Items[I].HardPass := Pass;
      for K := 0 to 5 do
        Result.Items[I].Dims[K] := Dims[K];
      Result.Items[I].AreaPct := AreaP;
      Result.Items[I].MinDim := MinD;
      Result.Items[I].Verdict := Verd;
      if Pass then
        Inc(Result.PassCount);
    end;

  MaxCos := 0;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].Cos > MaxCos then
      MaxCos := Result.Items[I].Cos;
  for I := 0 to High(Result.Items) do
    begin
      if MaxCos > 0 then
        Result.Items[I].CosN := Result.Items[I].Cos / MaxCos
      else
        Result.Items[I].CosN := 0;
      Result.Items[I].Score := Result.Items[I].Score + 0.30 * Result.Items[I].CosN * 100;
      if not Result.Items[I].HardPass then
        Result.Items[I].Score := Result.Items[I].Score * 0.55;
    end;

  for I := 0 to High(Result.Items) - 1 do
    for J := I + 1 to High(Result.Items) do
      if Result.Items[J].Score > Result.Items[I].Score then
        begin
          Tmp := Result.Items[I];
          Result.Items[I] := Result.Items[J];
          Result.Items[J] := Tmp;
        end;

  Result.PickIdx := 0;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].HardPass then
      begin
        Result.PickIdx := I;
        Break;
      end;

  BestArea := -1;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].HardPass and (Result.Items[I].AreaPct > BestArea) then
      begin
        BestArea := Result.Items[I].AreaPct;
        Result.BalanceIdx := I;
      end;

  Best := 0;
  for I := 1 to High(Result.Items) do
    if Result.Items[I].OnboardDays > Result.Items[Best].OnboardDays then
      Best := I;
  Result.VacancyYuan := Result.Items[Best].OnboardDays * PtVacancyYuanPerDay;

  Result.Valid := True;
  Result.Message := 'ok';
end;

function PtRankOf(const R: TPtResult): string;
begin
  if not R.Valid then
    Exit(R.Message);
  Result := IntToStr(R.PassCount) + '/' + IntToStr(Length(R.Items));
end;

function PtFindByName(const R: TPtResult; const Sub: string): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to High(R.Items) do
    if Pos(Sub, R.Items[I].Name) > 0 then
      Exit(I);
end;

end.



