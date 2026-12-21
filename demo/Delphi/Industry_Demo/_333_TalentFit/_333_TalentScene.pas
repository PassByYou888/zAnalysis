{ 333 - hiring shortlist from one sentence.

  The sentence a team lead types:

    招一个会Pascal的CV工程师，5年以上，成都，能带小组，预算25k以内

  Five slots come out of it (language pair, years, city, budget, team), and
  those slots are hard lines: a candidate who is perfect except for the city,
  or except for the language, is out.  That is the first half of the demo.

  The second half is the part managers get wrong.  Two survivors score within
  three points of each other, and one of them cannot start for sixty days.
  The score hides that; the six axis read does not.  A weighted average is a
  machine for hiding one bad axis - the shortest edge is where the risk lives.

  Eight candidates, all numbers on screen. }

unit _333_TalentScene;

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.Math;

const
  TtPoolCount = 8;
  TtAxisCount = 6;
  TtWarriorMin = 70.0;
  TtVacancyYuanPerDay = 1200.0;

type
  TSlot = record
    Key: string;
    Raw: string;
    Hit: Boolean;
    Value: Double;
  end;

  TTalent = record
    Name: string;
    Role: string;
    SkillTag: string;
    Years: Integer;
    City: string;
    Salary: Double;
    NoticeDays: Integer;
    TeamSize: Integer;
    Stability: Double;
    HasPascal: Boolean;
    HasCV: Boolean;
    HardPass: Boolean;
    Reject: string;
    Sem: Double;
    Score: Double;
    MinDim: Double;
    AreaPct: Double;
    Verdict: string;
    Dims: array [0 .. TtAxisCount - 1] of Double;
  end;

  TTalentResult = record
    Query: string;
    Tokens: TArray<string>;
    Slots: array [0 .. 4] of TSlot;
    Items: TArray<TTalent>;
    PassCount, PickIdx, RunnerIdx: Integer;
    Valid: Boolean;
    Message: string;
    VacancyYuan: Double;
  end;

  TTalentScene = class
  private
    FR: TTalentResult;
    FReport: TStringList;
    FFails: Integer;
    procedure AddCheck(const AName: string; const AOk: Boolean;
      const ADetail: string);
    procedure RunChecks;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    property Result_: TTalentResult read FR;
    function AxisName(const AIdx: Integer): string;
    function SlotAt(const AIdx: Integer): TSlot;
    function Report: string;
    function FailCount: Integer;
  end;

function TtTokenize(const S: string): TArray<string>;
function TtAnalyze(const AQuery: string): TTalentResult;

implementation

const
  QueryText = '招一个会Pascal的CV工程师，5年以上，成都，能带小组，预算25k以内';

  AxisNames: array [0 .. TtAxisCount - 1] of string =
    ('技能', '年限', '薪资', '到岗', '带队', '稳定');

  Lexicon: array [0 .. 15] of string =
    ('工程师', '成都', '重庆', '西安', '预算', '以内', '以上', '带小组', '带团队',
     '招', '会', '年', '能', '带', '人', '组');

{ --------------------------------------------------------------- tokenizer }

function TtTokenize(const S: string): TArray<string>;
var
  I, J, N, Best, BestLen: Integer;
  C: Char;
  Buf: string;
  HasLetter: Boolean;
begin
  SetLength(Result, 0);
  I := 1;
  while I <= Length(S) do
    begin
      C := S[I];
      if CharInSet(C, ['0' .. '9', 'A' .. 'Z', 'a' .. 'z']) then
        begin
          Buf := '';
          HasLetter := False;
          while (I <= Length(S)) and CharInSet(S[I],
            ['0' .. '9', 'A' .. 'Z', 'a' .. 'z', '.']) do
            begin
              Buf := Buf + S[I];
              if CharInSet(S[I], ['A' .. 'Z', 'a' .. 'z']) then HasLetter := True;
              Inc(I);
            end;
          N := Length(Result);
          SetLength(Result, N + 1);
          if HasLetter then
            Result[N] := Buf
          else
            Result[N] := Buf;
          Continue;
        end;
      if CharInSet(C, ['，', '。', '、', '；', '：', '！', '？', ' ', ',', '.']) then
        begin
          Inc(I);
          Continue;
        end;
      Best := -1;
      BestLen := 0;
      for J := 0 to High(Lexicon) do
        if (Length(Lexicon[J]) > BestLen)
          and (Length(Lexicon[J]) <= Length(S) - I + 1)
          and (Copy(S, I, Length(Lexicon[J])) = Lexicon[J]) then
          begin
            Best := J;
            BestLen := Length(Lexicon[J]);
          end;
      if Best >= 0 then
        begin
          N := Length(Result);
          SetLength(Result, N + 1);
          Result[N] := Lexicon[Best];
          Inc(I, BestLen);
        end
      else
        begin
          N := Length(Result);
          SetLength(Result, N + 1);
          Result[N] := C;
          Inc(I);
        end;
    end;
end;

function HasToken(const A: TArray<string>; const AWord: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to High(A) do
    if SameText(A[I], AWord) then Exit(True);
end;

{ '25k' is one token, and StrToFloat refuses it; the number is the part that
  carries the meaning, so read the leading digits and let the unit stay }
function NumPrefix(const S: string): Double;
var
  I, P: Integer;
  Buf: string;
begin
  Result := 0;
  Buf := '';
  for I := 1 to Length(S) do
    if CharInSet(S[I], ['0' .. '9', '.']) then Buf := Buf + S[I]
    else Break;
  if Buf = '' then Exit;
  P := 0;
  while (P < Length(Buf)) and CharInSet(Buf[P + 1], ['0' .. '9', '.']) do Inc(P);
  Result := StrToFloatDef(Copy(Buf, 1, P), 0);
end;

function NextNumberFrom(const A: TArray<string>; const AFrom: Integer): Double;
var
  J: Integer;
begin
  Result := 0;
  for J := AFrom + 1 to High(A) do
    if (Length(A[J]) > 0) and CharInSet(A[J][1], ['0' .. '9']) then
      Exit(NumPrefix(A[J]));
end;

{ ------------------------------------------------------------------- pool }

type
  TProw = record
    Name, Role, SkillTag, City: string;
    Years, NoticeDays, TeamSize: Integer;
    Salary, Stability: Double;
    HasPascal, HasCV: Boolean;
  end;

function Cand(const AName, ARole, ASkill, ACity: string; const AYears, ANotice,
  ATeam: Integer; const ASalary, AStab: Double; const APascal, ACV: Boolean): TProw;
begin
  Result.Name := AName;
  Result.Role := ARole;
  Result.SkillTag := ASkill;
  Result.City := ACity;
  Result.Years := AYears;
  Result.NoticeDays := ANotice;
  Result.TeamSize := ATeam;
  Result.Salary := ASalary;
  Result.Stability := AStab;
  Result.HasPascal := APascal;
  Result.HasCV := ACV;
end;

procedure BuildPool(out P: TArray<TProw>);
begin
  SetLength(P, TtPoolCount);
  P[0] := Cand('孙浩', 'CV 算法', 'Pascal + CV', '成都', 8, 20, 6, 21, 92, True, True);
  P[1] := Cand('刘洋', 'CV 算法', 'Pascal + CV', '成都', 8, 60, 6, 22, 92, True, True);
  P[2] := Cand('张伟', 'CV 平台', 'Pascal + CV', '成都', 10, 30, 8, 24.5, 78, True, True);
  P[3] := Cand('王强', 'CV 算法', 'Pascal + CV', '重庆', 12, 15, 10, 23, 80, True, True);
  P[4] := Cand('李静', 'CV 算法', 'C++ 为主', '成都', 7, 25, 3, 20, 85, False, True);
  P[5] := Cand('陈曦', 'CV 算法', 'Pascal + CV', '成都', 3, 15, 0, 15, 70, True, True);
  P[6] := Cand('周琳', '上位机', 'Pascal', '成都', 9, 30, 1, 26, 80, True, False);
  P[7] := Cand('何斌', 'CV 架构', 'Pascal + CV', '成都', 9, 45, 5, 28, 86, True, True);
end;

function AxesOf(const P: TProw; out D: array of Double;
  out MinDim, AreaPct: Double): Boolean;
var
  I: Integer;
  S: Double;
begin
  if P.HasPascal and P.HasCV then D[0] := 100
  else if P.HasPascal then D[0] := 55
  else D[0] := 40;

  D[1] := P.Years * 12.5;
  if D[1] > 100 then D[1] := 100;

  { salary against the budget line: 18k is free, 30k is over the ceiling }
  D[2] := 100 - 55 * (P.Salary - 18) / 12;
  if D[2] < 0 then D[2] := 0;
  if D[2] > 100 then D[2] := 100;

  if P.NoticeDays <= 15 then D[3] := 100
  else if P.NoticeDays <= 30 then D[3] := 80
  else if P.NoticeDays <= 45 then D[3] := 60
  else if P.NoticeDays <= 60 then D[3] := 40
  else D[3] := 20;

  D[4] := P.TeamSize * 15;
  if D[4] > 100 then D[4] := 100;

  D[5] := P.Stability;

  MinDim := D[0];
  for I := 1 to TtAxisCount - 1 do
    if D[I] < MinDim then MinDim := D[I];
  S := 0;
  for I := 0 to TtAxisCount - 1 do
    S := S + D[I] * D[(I + 1) mod TtAxisCount];
  AreaPct := S / 600.0;
  Result := True;
end;

function TtAnalyze(const AQuery: string): TTalentResult;
var
  Pool: TArray<TProw>;
  T: TTalent;
  I, J, K: Integer;
  Dims: array [0 .. TtAxisCount - 1] of Double;
  MinDim, AreaPct, MaxSal, BestScore: Double;
  Slots: array [0 .. 4] of TSlot;
  Num: Double;
begin
  Result.Valid := False;
  Result.Query := Trim(AQuery);
  if Result.Query = '' then Exit;
  Result.Tokens := TtTokenize(Result.Query);
  Result.Valid := True;
  Result.Message := IntToStr(Length(Result.Tokens)) + ' 个词';

  { skills and city are not in the lexicon; the sentence is searched directly,
    because a lexicon that only serves the cosine must not decide a hard line }
  Slots[0].Key := '技能';
  Slots[0].Hit := HasToken(Result.Tokens, 'Pascal') or HasToken(Result.Tokens, 'CV');
  if Slots[0].Hit then Slots[0].Raw := 'Pascal + CV';
  Slots[1].Key := '年限';
  Slots[1].Hit := False;
  for I := 0 to High(Result.Tokens) do
    if SameText(Result.Tokens[I], '年') and (I > 0) then
      begin
        Num := NumPrefix(Result.Tokens[I - 1]);
        if Num > 0 then
          begin
            Slots[1].Hit := True;
            Slots[1].Value := Num;
            Slots[1].Raw := FormatFloat('0', Num) + ' 年以上';
          end;
      end;
  Slots[2].Key := '城市';
  Slots[2].Hit := HasToken(Result.Tokens, '成都') or HasToken(Result.Tokens, '重庆')
    or HasToken(Result.Tokens, '西安');
  if HasToken(Result.Tokens, '成都') then Slots[2].Raw := '成都'
  else if HasToken(Result.Tokens, '重庆') then Slots[2].Raw := '重庆'
  else if HasToken(Result.Tokens, '西安') then Slots[2].Raw := '西安';
  Slots[3].Key := '预算';
  Slots[3].Hit := False;
  for I := 0 to High(Result.Tokens) do
    if Result.Tokens[I] = '预算' then
      begin
        Num := NextNumberFrom(Result.Tokens, I);
        if Num > 0 then
          begin
            Slots[3].Hit := True;
            Slots[3].Value := Num;
            Slots[3].Raw := FormatFloat('0', Num) + 'k';
          end;
      end;
  Slots[4].Key := '带队';
  Slots[4].Hit := HasToken(Result.Tokens, '带小组') or HasToken(Result.Tokens, '带团队')
    or (HasToken(Result.Tokens, '带') and HasToken(Result.Tokens, '组'));
  if Slots[4].Hit then Slots[4].Raw := '要带小组';
  for I := 0 to 4 do
    Result.Slots[I] := Slots[I];

  BuildPool(Pool);
  SetLength(Result.Items, TtPoolCount);
  for I := 0 to High(Pool) do
    begin
      T.Name := Pool[I].Name;
      T.Role := Pool[I].Role;
      T.SkillTag := Pool[I].SkillTag;
      T.Years := Pool[I].Years;
      T.City := Pool[I].City;
      T.Salary := Pool[I].Salary;
      T.NoticeDays := Pool[I].NoticeDays;
      T.TeamSize := Pool[I].TeamSize;
      T.Stability := Pool[I].Stability;
      T.HasPascal := Pool[I].HasPascal;
      T.HasCV := Pool[I].HasCV;
      T.Reject := '';
      T.HardPass := True;
      T.Sem := 0;

      if Slots[2].Hit and (T.City <> Slots[2].Raw) then
        begin
          T.HardPass := False;
          T.Reject := '城市 ' + T.City;
        end;
      if Slots[0].Hit and not (T.HasPascal and T.HasCV) then
        begin
          T.HardPass := False;
          if not T.HasPascal then T.Reject := '不会 Pascal'
          else T.Reject := '没有 CV';
        end;
      if Slots[1].Hit and (T.Years < Round(Slots[1].Value)) then
        begin
          T.HardPass := False;
          T.Reject := IntToStr(T.Years) + ' 年 < ' + FormatFloat('0', Slots[1].Value);
        end;
      if Slots[4].Hit and (T.TeamSize < 2) then
        begin
          T.HardPass := False;
          T.Reject := '没带过人';
        end;
      if Slots[3].Hit and (T.Salary > Slots[3].Value) then
        begin
          T.HardPass := False;
          T.Reject := FormatFloat('0.0', T.Salary) + 'k 超预算';
        end;

      AxesOf(Pool[I], Dims, MinDim, AreaPct);
      for K := 0 to TtAxisCount - 1 do
        T.Dims[K] := Dims[K];
      T.MinDim := MinDim;
      T.AreaPct := AreaPct;
      if T.MinDim >= TtWarriorMin then
        T.Verdict := '六边形战士'
      else
        T.Verdict := '偏科：' + AxisNames[0] + '…';
      Result.Items[I] := T;
    end;

  { the score deliberately leaves 到岗 out of it: a weighted average over the
    five desk qualities quietly forgives a sixty day notice period, and that is
    exactly the mistake this screen is meant to expose }
  for I := 0 to High(Result.Items) do
    begin
      T := Result.Items[I];
      T.Score := (T.Dims[0] + T.Dims[1] + T.Dims[2] + T.Dims[4] + T.Dims[5]) / 5;
      if not T.HardPass then T.Score := T.Score * 0.55;
      { the verdict names the short edge, not the first axis }
      if T.MinDim < TtWarriorMin then
        begin
          K := 0;
          for J := 1 to TtAxisCount - 1 do
            if T.Dims[J] < T.Dims[K] then K := J;
          T.Verdict := '偏科：' + AxisNames[K] + '只有 '
            + FormatFloat('0', T.MinDim);
        end;
      Result.Items[I] := T;
    end;

  for I := 0 to High(Result.Items) - 1 do
    for K := I + 1 to High(Result.Items) do
      if (Result.Items[K].HardPass and not Result.Items[I].HardPass)
        or ((Result.Items[K].HardPass = Result.Items[I].HardPass)
        and (Result.Items[K].Score > Result.Items[I].Score)) then
        begin
          T := Result.Items[I];
          Result.Items[I] := Result.Items[K];
          Result.Items[K] := T;
        end;

  Result.PassCount := 0;
  Result.PickIdx := -1;
  Result.RunnerIdx := -1;
  BestScore := -1;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].HardPass then
      begin
        Inc(Result.PassCount);
        if Result.Items[I].Score > BestScore then
          begin
            BestScore := Result.Items[I].Score;
            Result.PickIdx := I;
          end;
      end;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].HardPass and (I <> Result.PickIdx) then
      begin
        Result.RunnerIdx := I;
        Break;
      end;

  MaxSal := 0;
  for I := 0 to High(Result.Items) do
    if Result.Items[I].HardPass and (Result.Items[I].Salary > MaxSal) then
      MaxSal := Result.Items[I].Salary;

  { the empty seat is not free: every day it stays empty costs 1200 yuan, and
    the notice period is what sets the bill }
  Result.VacancyYuan := 0;
  if Result.PickIdx >= 0 then
    Result.VacancyYuan := Result.Items[Result.PickIdx].NoticeDays *
      TtVacancyYuanPerDay;
end;

{ ------------------------------------------------------------------ scene }

constructor TTalentScene.Create;
begin
  inherited Create;
  FReport := TStringList.Create;
end;

destructor TTalentScene.Destroy;
begin
  FReport.Free;
  inherited Destroy;
end;

procedure TTalentScene.Prepare;
begin
  FR := TtAnalyze(QueryText);
  RunChecks;
end;

function TTalentScene.Report: string;
begin
  Result := FReport.Text;
end;

function TTalentScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TTalentScene.AxisName(const AIdx: Integer): string;
begin
  if (AIdx >= 0) and (AIdx < TtAxisCount) then Result := AxisNames[AIdx]
  else Result := '';
end;

function TTalentScene.SlotAt(const AIdx: Integer): TSlot;
begin
  Result := FR.Slots[AIdx];
end;

procedure TTalentScene.AddCheck(const AName: string; const AOk: Boolean;
  const ADetail: string);
begin
  if AOk then
    FReport.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      Inc(FFails);
      FReport.Add('FAIL  ' + AName + '  ' + ADetail);
    end;
end;

function FindName(const R: TTalentResult; const AName: string): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to High(R.Items) do
    if R.Items[I].Name = AName then Exit(I);
end;

procedure TTalentScene.RunChecks;
var
  I, Pk, Ly, Zw, Bh: Integer;
  Gap, AreaGap: Double;
begin
  AddCheck('pool-size', Length(FR.Items) = TtPoolCount,
    IntToStr(Length(FR.Items)) + ' 人候选池');
  AddCheck('analyze-valid', FR.Valid, FR.Message);
  AddCheck('token-count', Length(FR.Tokens) >= 10,
    IntToStr(Length(FR.Tokens)) + ' 个词');
  AddCheck('token-keeps-ascii', HasToken(FR.Tokens, 'Pascal') and
    HasToken(FR.Tokens, 'CV'), 'Pascal 与 CV 各自成词');
  AddCheck('slot-skill', FR.Slots[0].Hit and (FR.Slots[0].Raw = 'Pascal + CV'),
    FR.Slots[0].Raw);
  AddCheck('slot-years', FR.Slots[1].Hit and
    (Abs(FR.Slots[1].Value - 5) < 0.01), FR.Slots[1].Raw);
  AddCheck('slot-city', FR.Slots[2].Hit and (FR.Slots[2].Raw = '成都'),
    FR.Slots[2].Raw);
  AddCheck('slot-budget', FR.Slots[3].Hit and (Abs(FR.Slots[3].Value - 25) < 0.01),
    FR.Slots[3].Raw);
  AddCheck('slot-team', FR.Slots[4].Hit, FR.Slots[4].Raw);

  AddCheck('pass-count', FR.PassCount = 3, IntToStr(FR.PassCount) + '/8 过硬约束');
  Pk := FindName(FR, '孙浩');
  Ly := FindName(FR, '刘洋');
  Zw := FindName(FR, '张伟');
  Bh := FindName(FR, '何斌');
  AddCheck('reject-chongqing', not FR.Items[FindName(FR, '王强')].HardPass,
    '重庆，城市是硬线');
  AddCheck('reject-no-pascal', not FR.Items[FindName(FR, '李静')].HardPass,
    'C++ 为主，不会 Pascal');
  AddCheck('reject-junior', not FR.Items[FindName(FR, '陈曦')].HardPass,
    '3 年 < 5 年');
  AddCheck('reject-no-team', not FR.Items[FindName(FR, '周琳')].HardPass,
    '没人可带');
  AddCheck('reject-over-budget', not FR.Items[Bh].HardPass,
    '28k > 25k');

  AddCheck('pick-is-sunhao', (Pk >= 0) and (FR.PickIdx = Pk),
    FR.Items[FR.PickIdx].Name + ' 第 ' + IntToStr(FR.PickIdx + 1) + ' 位');
  AddCheck('pick-is-warrior', FR.Items[Pk].MinDim >= TtWarriorMin,
    '最短边 ' + FormatFloat('0', FR.Items[Pk].MinDim));
  AddCheck('zhangwei-warrior', FR.Items[Zw].MinDim >= TtWarriorMin,
    '张伟 最短边 ' + FormatFloat('0', FR.Items[Zw].MinDim));
  AddCheck('liuyang-lopsided', Pos('偏科', FR.Items[Ly].Verdict) > 0,
    FR.Items[Ly].Verdict);
  AddCheck('liuyang-short-edge-is-notice', Pos('到岗', FR.Items[Ly].Verdict) > 0,
    '短板是到岗，不是技能');

  Gap := Abs(FR.Items[Pk].Score - FR.Items[Ly].Score);
  AreaGap := FR.Items[Pk].AreaPct - FR.Items[Ly].AreaPct;
  AddCheck('score-gap-small', Gap < 4, '分差 ' + FormatFloat('0.0', Gap));
  AddCheck('area-gap-large', AreaGap > 8, '面积 '
    + FormatFloat('0', FR.Items[Pk].AreaPct) + '% vs '
    + FormatFloat('0', FR.Items[Ly].AreaPct) + '%');

  AddCheck('dim-notice-60', Abs(FR.Items[Ly].Dims[3] - 40) < 0.01,
    '60 天 → ' + FormatFloat('0', FR.Items[Ly].Dims[3]));
  AddCheck('dim-notice-20', Abs(FR.Items[Pk].Dims[3] - 80) < 0.01,
    '20 天 → ' + FormatFloat('0', FR.Items[Pk].Dims[3]));
  AddCheck('dim-skill-full', Abs(FR.Items[Pk].Dims[0] - 100) < 0.01,
    'Pascal + CV → 100');
  AddCheck('dim-skill-half', Abs(FR.Items[FindName(FR, '周琳')].Dims[0] - 55) < 0.01,
    '只有 Pascal → 55');
  AddCheck('dim-salary', (FR.Items[Pk].Dims[2] > 80) and
    (FR.Items[Pk].Dims[2] < 90), '21k / 25k → '
    + FormatFloat('0', FR.Items[Pk].Dims[2]));
  AddCheck('axis-count', Length(FR.Items[Pk].Dims) = TtAxisCount,
    '六维：' + AxisNames[0] + ' ' + AxisNames[1] + ' ' + AxisNames[2] + ' '
    + AxisNames[3] + ' ' + AxisNames[4] + ' ' + AxisNames[5]);

  AddCheck('vacancy-money', Abs(FR.VacancyYuan - 20 * TtVacancyYuanPerDay) < 1,
    '空 20 天 = ' + FormatFloat('0', FR.VacancyYuan) + ' 元；'
    + '换成 60 天的那位是 ' + FormatFloat('0', 60 * TtVacancyYuanPerDay));

  AddCheck('deterministic', Abs(TtAnalyze(QueryText).Items[0].Score -
    FR.Items[0].Score) < 1e-9, FormatFloat('0.0', FR.Items[0].Score) + ' 两次同分');

  FReport.Insert(0, 'CHECKS=' + IntToStr(FReport.Count) + ' PASS='
    + IntToStr(FReport.Count - FFails) + ' FAIL=' + IntToStr(FFails)
    + ' 演示 _333_TalentFit');

  FReport.Add('--- 候选池 ---');
  for I := 0 to High(FR.Items) do
    FReport.Add(Format('ROW %d %s pass=%d score=%.2f min=%.0f area=%.0f '
      + 'salary=%.1f notice=%d team=%d verdict=%s', [I + 1, FR.Items[I].Name,
      Ord(FR.Items[I].HardPass), FR.Items[I].Score, FR.Items[I].MinDim,
      FR.Items[I].AreaPct, FR.Items[I].Salary, FR.Items[I].NoticeDays,
      FR.Items[I].TeamSize, FR.Items[I].Verdict]));
end;

end.
