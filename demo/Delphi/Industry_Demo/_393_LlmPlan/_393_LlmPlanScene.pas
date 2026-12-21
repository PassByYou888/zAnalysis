unit _393_LlmPlanScene;

{

  393 v5 - scene intelligence.

  The v4 build priced a pasted table and split a monthly budget across four
  roles.  That answers "what is cheap", not "what should I use, and when".

  This unit adds the two things the plan was missing:

    1. a use scenario (office clerk, coder on payroll, indie coder, docs and
       research, film/video production, companion role play).  A scenario is
       simply a weight vector over eight capability domains plus the hours in
       which the human is actually awake, which is what decides whether the
       cheap idle window is even usable.
    2. a per-model capability profile over the same eight domains, derived
       from the model name/vendor priors and the parsed price level, so the
       radar chart and the weighted quality score share one source of truth.

  Everything here is deterministic: same paste + same scenario = same plan.

}

{$H+}

interface

uses
  System.SysUtils, System.Classes, System.Math, System.StrUtils,
  Z.Cost.LlmPlan;

const
  LlmDomainCount = 8;

  { the eight domains every profile is expressed in }
  LlmDomainNames: array [0 .. LlmDomainCount - 1] of string = (
    '通用问答', '文案办公', '代码工程', '长文研究',
    '图像多模态', '视频影视', '陪伴角色', '数学推理');

type
  TLlmDomainArray = array [0 .. LlmDomainCount - 1] of Double;

  TUseScene = (usOffice, usCodingWork, usCodingSolo, usDocs, usVideo, usCompanion);

const
  SceneCount = 6;

  SceneNames: array [0 .. SceneCount - 1] of string = (
    '办公白领 · 白天为主',
    '打工人编程 · 白天为主',
    '独立开发者编程 · 全天可用',
    '文档 / 研究 · 白天 + 晚间',
    '影视制作 · 24 小时',
    '赛博伴侣 · 24 小时陪伴');

function SceneWeights(const S: TUseScene): TLlmDomainArray;
function SceneHours(const S: TUseScene): Integer;
function SceneNightShare(const S: TUseScene): Double;
function SceneCacheHit(const S: TUseScene): Double;
function SceneNote(const S: TUseScene): string;
function SceneSchedule(const S: TUseScene): string;

{ per-model capability over the eight domains, 0..10 }
function ModelDomains(const Name, Vendor: string; const Score: Double): TLlmDomainArray;
{ sum(w_d * cap_d) / sum(w_d) - the quality the user actually feels }
function WeightedQuality(const Prof, Weights: TLlmDomainArray): Double;
{ same, but the profile is rebuilt from a model slot }
function ModelWeightedQuality(const M: TLlmModel; const Weights: TLlmDomainArray): Double;

{ the text the user is told to copy into any chat model }
function PromptTemplate: string;

{ a global (not China-only) price list in the shape the parser expects }
function GlobalSampleText: string;

type
  TLlmSavings = record
    TokensMonthK: Double;
    SceneQuality: Double;
    FlagshipIdx: Integer;
    FlagshipName: string;
    FlagshipCost: Double;
    SingleIdx: Integer;
    SingleName: string;
    SingleCost: Double;
    PlanCost: Double;
    SaveVsFlagship: Double;    { 0..1 }
    SaveVsSingle: Double;
    { demand side: what the human actually consumes at a given pace, as
      opposed to the capacity the budget could buy }
    ReqDay: Double;
    DemandK: Double;           { thousands of tokens per day at that pace }
    DemandCost: Double;        { plan priced at the demand, yuan per month }
    DemandFlagship: Double;    { flagship priced at the demand }
    DemandSave: Double;        { 0..1 }
    CapacityMultiple: Double;  { plan capacity / demand }
    Ok: Boolean;
  end;

function BuildSavings(const Inp: TLlmInput; const Res: TLlmResult;
  const Weights: TLlmDomainArray; out S: TLlmSavings): string;

implementation

{ ---------------------------------------------------------------- scenarios }

function SceneWeights(const S: TUseScene): TLlmDomainArray;
begin
  { order: 问答 办公 代码 长文 图像 视频 陪伴 数学 }
  case S of
    usOffice:
      begin
        Result[0] := 0.24; Result[1] := 0.34; Result[2] := 0.04; Result[3] := 0.22;
        Result[4] := 0.06; Result[5] := 0.02; Result[6] := 0.03; Result[7] := 0.05;
      end;
    usCodingWork:
      begin
        Result[0] := 0.10; Result[1] := 0.09; Result[2] := 0.46; Result[3] := 0.15;
        Result[4] := 0.03; Result[5] := 0.02; Result[6] := 0.03; Result[7] := 0.12;
      end;
    usCodingSolo:
      begin
        Result[0] := 0.08; Result[1] := 0.06; Result[2] := 0.50; Result[3] := 0.12;
        Result[4] := 0.03; Result[5] := 0.02; Result[6] := 0.04; Result[7] := 0.15;
      end;
    usDocs:
      begin
        Result[0] := 0.14; Result[1] := 0.26; Result[2] := 0.05; Result[3] := 0.42;
        Result[4] := 0.05; Result[5] := 0.02; Result[6] := 0.02; Result[7] := 0.04;
      end;
    usVideo:
      begin
        Result[0] := 0.05; Result[1] := 0.11; Result[2] := 0.05; Result[3] := 0.09;
        Result[4] := 0.21; Result[5] := 0.40; Result[6] := 0.03; Result[7] := 0.06;
      end;
  else
    { companion: 24 h, night heavy, but must still be cheap per token }
    begin
      Result[0] := 0.15; Result[1] := 0.09; Result[2] := 0.03; Result[3] := 0.07;
      Result[4] := 0.05; Result[5] := 0.05; Result[6] := 0.51; Result[7] := 0.05;
    end;
  end;
end;

function SceneHours(const S: TUseScene): Integer;
begin
  case S of
    usOffice: Result := 9;
    usCodingWork: Result := 10;
    { an indie coder, a render queue and a companion all run around the clock:
      the night window is theirs to use, which is the whole point of the plan }
    usCodingSolo: Result := 24;
    usDocs: Result := 12;
    usVideo: Result := 24;
  else
    Result := 24;
  end;
end;

function SceneNightShare(const S: TUseScene): Double;
begin
  { the solver keeps the night share inside a band around this value }
  case S of
    usOffice: Result := 0.10;
    usCodingWork: Result := 0.14;
    usCodingSolo: Result := 0.42;
    usDocs: Result := 0.24;
    usVideo: Result := 0.56;
  else
    Result := 0.48;
  end;
end;

function SceneCacheHit(const S: TUseScene): Double;
begin
  { long repeated system prompts: docs/research and companion score highest }
  case S of
    usOffice: Result := 0.34;
    usCodingWork: Result := 0.42;
    usCodingSolo: Result := 0.44;
    usDocs: Result := 0.52;
    usVideo: Result := 0.30;
  else
    Result := 0.58;
  end;
end;

function SceneNote(const S: TUseScene): string;
begin
  case S of
    usOffice:
      Result := '老板的活、会议纪要和周报都压在 9:00-19:00：夜间折扣基本用不上，' +
        '重点是把长文档甩给便宜的长文档，白天主力留给人机交互。';
    usCodingWork:
      Result := '给别人打工的编程：白天在工位，晚上没劲写码，所以夜间窗口只排' +
        '跑测试、批量重构这类能挂机的活，主战场仍是白天主力模型。';
    usCodingSolo:
      Result := '自己给自己干：作息是散的，凌晨也在写码。夜间折扣可以吃满，' +
        '但白天交互必须留一个够快的模型，不能全靠便宜的批量档。';
    usDocs:
      Result := '文档与研究是"读得多、写得少"：长文档吃缓存最划算，晚间把' +
        '长材料的摘要、对照、翻译压到空闲价。';
    usVideo:
      Result := '影视制作 24 小时不断线：白天做创意与分镜，夜里做批量渲染与' +
        '脚本文案，夜间份额拉高，权重压在多模态与视频两个域。';
  else
    Result := '赛博伴侣是陪伴型需求：随时在、随时回，成本敏感度极高，' +
      '所以把便宜的陪伴档顶到夜间和碎片时间，白天留一个高情商档兜情绪。';
  end;
end;

function SceneSchedule(const S: TUseScene): string;
begin
  case S of
    usOffice:
      Result := '08:30-12:00 办公主力：邮件、纪要、表格 · 12:00-14:00 轻活档：检索、翻译 ' +
        '· 14:00-19:00 办公主力：方案、复盘 · 19:00 后只留夜间批量跑离线整理';
    usCodingWork:
      Result := '09:00-12:30 代码主力：设计、改码 · 12:30-14:00 轻活：单测、注释 ' +
        '· 14:00-19:00 代码主力：联调 · 20:00-02:00 夜间批量：跑测试、重构（打折）';
    usCodingSolo:
      Result := '10:00-14:00 代码主力 · 14:00-18:00 长文/设计档 · 18:00-24:00 夜间批量：' +
        '大规模重构、生成用例 · 00:00-06:00 夜间批量继续，吃满空闲折扣';
    usDocs:
      Result := '09:00-12:00 长文档主力：精读、对照 · 12:00-14:00 轻活：摘要、翻译 ' +
        '· 14:00-20:00 长文档主力：写作 · 20:00-01:00 夜间批量：语料清洗、批量摘要';
    usVideo:
      Result := '09:00-13:00 多模态主力：分镜、参考图 · 13:00-19:00 视频档：脚本、配音文案 ' +
        '· 19:00-03:00 夜间批量：批量渲染、字幕、切条 · 03:00-09:00 兜底队列';
  else
    Result := '全天在线：白天高情商档顶交互（09:00-24:00），夜间换便宜陪伴档接长聊 ' +
      '（00:00-09:00），闲聊类全部走夜间价，重要情绪对话才切回高情商档';
  end;
end;

{ ------------------------------------------------------------ model profile }

function ModelDomains(const Name, Vendor: string; const Score: Double): TLlmDomainArray;
var
  L, V: string;
  I: Integer;
  Base: Double;

  procedure Bump(const Domain: Integer; const Delta: Double);
  begin
    if (Domain >= 0) and (Domain < LlmDomainCount) then
      Result[Domain] := Result[Domain] + Delta;
  end;

  function Has(const Key: string): Boolean;
  begin
    Result := Pos(Key, L) > 0;
  end;

begin
  L := LowerCase(Name);
  V := LowerCase(Vendor);
  Base := EnsureRange(Score, 4.0, 10.0);
  for I := 0 to LlmDomainCount - 1 do
    Result[I] := Base;

  { coding }
  if Has('coder') or Has('code') then
    Bump(2, 1.1);
  if Has('deepseek') then
    begin Bump(2, 0.7); Bump(7, 0.5); end;
  if Has('claude') or Has('opus') or Has('sonnet') then
    begin Bump(2, 0.8); Bump(1, 0.4); end;
  if Has('qwen') or Has('codex') then
    Bump(2, 0.5);
  if Has('glm') then
    Bump(1, 0.4);

  { long context research }
  if Has('kimi') then
    begin Bump(3, 1.0); Bump(1, 0.3); end;
  if Has('gemini') then
    begin Bump(3, 0.8); Bump(4, 0.9); end;
  if Has('claude') then
    Bump(3, 0.4);
  if Has('1m') or Has('2m') then
    Bump(3, 0.3);

  { multimodal }
  if Has('vl') or Has('vision') or Has('omni') or Has('multimodal') then
    Bump(4, 1.2);
  if Has('gpt-4o') or Has('gpt-5') or Has('gemini') or Has('doubao') then
    Bump(4, 0.6);

  { video / film }
  if Has('sora') or Has('veo') or Has('kling') or Has('vidu') or Has('seedance') then
    Bump(5, 1.6);
  if Has('doubao') or Has('seed') or Has('gemini') or Has('grok') then
    Bump(5, 0.4);

  { companion / role play }
  if Has('roleplay') or Has('character') or Has('companion') or Has('waifu') then
    Bump(6, 1.8);
  if Has('grok') or Has('chat') or Has('doubao') or Has('spark') then
    Bump(6, 0.7);
  if Pos('月之暗面', Vendor) > 0 then
    Bump(6, 0.3);

  { math / reasoning }
  if Has('o1') or Has('o3') or Has('o4') or Has('r1') or Has('reason') or Has('thinking') then
    Bump(7, 1.3);
  if Has('deepseek') or Has('gemini') then
    Bump(7, 0.4);

  { office writing }
  if Has('gpt') or Has('claude') or Has('doubao') or Has('qwen') or Has('glm') then
    Bump(1, 0.5);

  for I := 0 to LlmDomainCount - 1 do
    Result[I] := EnsureRange(Result[I], 1.0, 10.0);
end;

function WeightedQuality(const Prof, Weights: TLlmDomainArray): Double;
var
  I: Integer;
  SumW, Sum: Double;
begin
  SumW := 0;
  Sum := 0;
  for I := 0 to LlmDomainCount - 1 do
    begin
      SumW := SumW + Max(Weights[I], 0);
      Sum := Sum + Max(Weights[I], 0) * Prof[I];
    end;
  if SumW <= 0 then
    Result := 0
  else
    Result := Sum / SumW;
end;

function ModelWeightedQuality(const M: TLlmModel; const Weights: TLlmDomainArray): Double;
begin
  Result := WeightedQuality(ModelDomains(M.Name, M.Vendor, M.DefaultScore), Weights);
end;

{ ------------------------------------------------------------------- prompts }

function PromptTemplate: string;
begin
  Result :=
    '请给我一份当前可用的主流大模型 API 价目与能力清单（全球范围，国内外都要），'#13#10 +
    '用 Markdown 表格输出，列固定为：'#13#10 +
    '  | 模型名称 | 厂商 | 输入价 | 输出价 | 缓存命中价 | 上下文长度 | 综合能力分 |'#13#10 +
    '要求：'#13#10 +
    '  1. 价格统一换算成「元 / 百万 tokens」，美元按 7.2 折算并在表后注明；'#13#10 +
    '  2. 上下文长度用 128K / 1M 这种写法；'#13#10 +
    '  3. 综合能力分给 0-10 的小数，按你最新评测给，别都写 9 分；'#13#10 +
    '  4. 只保留仍在售、能调 API 的模型，10-16 款即可；'#13#10 +
    '  5. 表后补一句：哪些厂商有夜间 / 闲时折扣或缓存折扣，折扣是多少。'#13#10#13#10 +
    '然后把整张表连同那句话，一起粘贴到本程序第 ② 页的粘贴框里。';
end;

function GlobalSampleText: string;
begin
  Result :=
    '以下为 2026 年 11 月全球主流大模型 API 价目（USD 已按 7.2 折算为元 / 百万 tokens）'#13#10 +
    #13#10 +
    '| 排名 | 模型 | 厂商 | 输入价 | 输出价 | 缓存命中价 | 上下文 | 能力分 |'#13#10 +
    '| --- | --- | --- | --- | --- | --- | --- | --- |'#13#10 +
    '| 1 | GPT-5.2-pro | OpenAI | 21.6 | 108 | 10.8 | 400K | 9.2 |'#13#10 +
    '| 2 | Claude-4.5-Opus | Anthropic | 21.6 | 108 | 2.16 | 200K | 9.1 |'#13#10 +
    '| 3 | Gemini-3-Pro | Google | 9.0 | 72 | 2.25 | 1M | 9.0 |'#13#10 +
    '| 4 | Grok-4.1 | xAI | 21.6 | 108 | 7.2 | 256K | 8.6 |'#13#10 +
    '| 5 | Doubao-Seed-2.1-pro | 字节豆包 | 6 | 30 | 1.2 | 256K | 8.7 |'#13#10 +
    '| 6 | DeepSeek-V4-pro | 深度求索 | 9 | 27 | 0.9 | 128K | 8.5 |'#13#10 +
    '| 7 | Qwen3.8-Max | 阿里通义 | 8 | 32 | 1.6 | 256K | 8.6 |'#13#10 +
    '| 8 | Kimi-K3 | 月之暗面 | 6.5 | 20 | 2.0 | 256K | 8.0 |'#13#10 +
    '| 9 | GLM-5.3 | 智谱AI | 8 | 28 | 1.6 | 128K | 8.2 |'#13#10 +
    '| 10 | MiniMax-M3 | 稀宇科技 | 2.1 | 8.4 | 0.8 | 200K | 7.6 |'#13#10 +
    '| 11 | Mistral-Large-3 | Mistral | 14.4 | 43.2 | 3.6 | 128K | 7.9 |'#13#10 +
    '| 12 | Llama-4-Maverick | Meta | 2.9 | 14.4 | 0.7 | 1M | 7.4 |'#13#10 +
    '| 13 | Hunyuan-Hy3 | 腾讯混元 | 1.0 | 4.0 | 0.25 | 128K | 7.0 |'#13#10 +
    '| 14 | DeepSeek-V4-flash | 深度求索 | 0.5 | 2.0 | 0.1 | 128K | 6.8 |'#13#10 +
    #13#10 +
    '注：DeepSeek 夜间 00:30-08:30 五折；豆包缓存命中按 0.2 倍计价。'#13#10;
end;

{ ------------------------------------------------------------------- savings }

function BuildSavings(const Inp: TLlmInput; const Res: TLlmResult;
  const Weights: TLlmDomainArray; out S: TLlmSavings): string;
var
  I: Integer;
  Tok, BestScore, BestCost, Q, Cost: Double;
  BestQ: Integer;
begin
  S := Default(TLlmSavings);
  Tok := Res.TokDay * Inp.Days;         { thousands of tokens per month }
  S.TokensMonthK := Tok;
  if (Tok <= 0) or (not Res.Ok) then
    Exit;

  { baseline A: one flagship for everything, no cache, no night price }
  BestQ := -1;
  BestScore := -1;
  for I := 0 to LlmMaxModels - 1 do
    if Inp.Models[I].Active then
      begin
        Q := ModelWeightedQuality(Inp.Models[I], Weights);
        if Q > BestScore then
          begin
            BestScore := Q;
            BestQ := I;
          end;
      end;
  if BestQ < 0 then
    Exit;
  S.FlagshipIdx := BestQ;
  S.FlagshipName := Inp.Models[BestQ].Name;
  S.SceneQuality := BestScore;
  S.FlagshipCost := EffectivePriceM(Inp, BestQ, 0, 1.0) * Tok / 1E6;

  { baseline B: the cheapest single model that still meets the quality floor }
  S.SingleIdx := -1;
  BestCost := 1E18;
  for I := 0 to LlmMaxModels - 1 do
    if Inp.Models[I].Active then
      begin
        Q := ModelWeightedQuality(Inp.Models[I], Weights);
        if Q + 1E-9 < Res.QTarget then
          Continue;
        Cost := EffectivePriceM(Inp, I, Inp.CacheHit, 1.0) * Tok / 1E6;
        if Cost < BestCost then
          begin
            BestCost := Cost;
            S.SingleIdx := I;
          end;
      end;
  if S.SingleIdx >= 0 then
    begin
      S.SingleName := Inp.Models[S.SingleIdx].Name;
      S.SingleCost := BestCost;
    end;

  { the plan itself: mixed price from the solver, night window allowed }
  S.PlanCost := Res.PlanPrice * Tok / 1E6;
  if S.FlagshipCost > 0 then
    S.SaveVsFlagship := EnsureRange(1 - S.PlanCost / S.FlagshipCost, 0, 0.99);
  if S.SingleCost > 0 then
    S.SaveVsSingle := EnsureRange(1 - S.PlanCost / S.SingleCost, -1, 0.99);
  S.Ok := True;

  { demand side.  The solver maximises tokens inside the budget, so Tok is a
    capacity figure, not a usage figure.  A human at 8 prompts per hour for the
    scene's awake hours needs far less; pricing that demand is what the user
    recognises as "my monthly bill" }
  S.ReqDay := Max(1, Inp.WorkHours) * 8;
  { MeanInK/MeanOutK are thousands of tokens, TokDay is tokens }
  S.DemandK := S.ReqDay * (Res.MeanInK + Res.MeanOutK) * 1000;
  if (S.DemandK > 0) and (Tok > 0) then
    begin
      S.CapacityMultiple := Tok / Inp.Days / S.DemandK;
      S.DemandCost := S.PlanCost / (Tok / Inp.Days) * S.DemandK;
      S.DemandFlagship := S.FlagshipCost / (Tok / Inp.Days) * S.DemandK;
      if S.DemandFlagship > 0 then
        S.DemandSave := EnsureRange(1 - S.DemandCost / S.DemandFlagship, 0, 0.99);
    end;

  Result :=
    Format('【省钱账】场景质量目标 %.2f · 预算 %s 元/月 · %d 天 × 每天 %d 小时',
      [Res.QTarget, Money(Inp.Budget), Inp.Days, Inp.WorkHours]) + sLineBreak +
    Format('  ① 按你的实际用量：每天 %s 次请求 × 平均 %.2fk tokens = %.2fM tokens/天',
      [FormatFloat('#,##0', S.ReqDay), Res.MeanInK + Res.MeanOutK, S.DemandK / 1E6]) + sLineBreak +
    Format('     本方案（四档混合 + 缓存 + 夜间价）：%s 元/月',
      [Money(S.DemandCost)]) + sLineBreak +
    Format('     全用场景最强 %s（无缓存、无夜间价）：%s 元/月',
      [S.FlagshipName, Money(S.DemandFlagship)]) + sLineBreak +
    Format('     → 省 %s 元/月（%.1f%%），一年省 %s 元',
      [Money(S.DemandFlagship - S.DemandCost), S.DemandSave * 100,
       Money((S.DemandFlagship - S.DemandCost) * 12)]) + sLineBreak +
    Format('  ② 若把预算 %s 元用完：可跑 %s tokens/月（%.1fM/天），是你实际用量的 %.1f 倍',
      [Money(Inp.Budget), Tokens(Tok), Res.TokDay / 1E6, S.CapacityMultiple]) + sLineBreak +
    Format('     同样用量下顶级模型要 %s 元/月，本方案 %s 元/月 → 单价省 %.1f%%',
      [Money(S.FlagshipCost), Money(S.PlanCost), S.SaveVsFlagship * 100]) + sLineBreak +
    Format('  ③ 基线B 单一最便宜达标模型 %s：%s 元/月，本方案再省 %s 元（%.1f%%）',
      [IfThen(S.SingleIdx >= 0, S.SingleName, '（无单一模型达标）'), Money(S.SingleCost),
       Money(S.SingleCost - S.PlanCost), S.SaveVsSingle * 100]);
end;

end.
