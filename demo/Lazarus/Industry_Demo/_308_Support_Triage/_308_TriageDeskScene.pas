unit _308_TriageDeskScene;

{

  Demo 308 - support ticket triage desk.

  Story: four service queues, one thousand tickets a day, 6.5 minutes of agent
  time each. The model reads Chinese text, sorts the ticket into a queue and
  reports how sure it is. Tickets it is sure about are answered without an
  agent; tickets it is unsure about go to a human queue, unchanged.

  This unit owns the data and the three drawings; the window owns the controls.

    * the confusion matrix on a held-out set, so the accuracy is auditable;
    * the confidence gate: coverage falls and accuracy rises as the margin
      threshold rises, which is where the "auto" policy is actually chosen;
    * the labour bill: minutes before and after, with the rework for wrong
      auto-labels charged against the saving.

  The language work is real: jieba is not available here, so tokens are CJK
  unigrams plus adjacent bigrams (see Z.Industry.SupportTriage). Everything
  numeric comes from that unit; this unit only builds the corpus and draws.

  The gate is not frozen either: the window can pin the threshold by hand and
  the whole page re-reads the same evaluation at that gate.

}

{$mode delphi}{$H+}

interface

uses
  SysUtils, Math, Classes, StrUtils, LazUTF8,
  Z.Core, Z.Geometry2D, Z.MemoryRaster,
  LearnDemo.Canvas, LearnDemo.Kit,
  IndustryDemo.Check,
  Z.Industry.Common, Z.Industry.SupportTriage;

type
  TTriageDeskScene = class
  private
    FSeed: Int64;
    FModel: TTrModel;
    FAll: TTrDocs;
    FTrain, FTest: TTrDocs;
    FClasses: TArray<string>;
    FMatrix: TArray<TArray<Integer>>;
    FThresholds, FCoverage, FAccuracy: TArray<Double>;
    FPolicy, FPolicyAuto: Double;
    FPolicyEval: TTrEval;
    FAllEval: TTrEval;
    FEcon: TTrEcon;
    FTrueTest: array of Integer;
    FChecks: TDemoChecks;
    FTraceFile: string;
    function NextUniform: Double;
    procedure ST(const Stage: string);
    procedure GenerateCorpus;
    function PickTemplate(const Queue: Integer): string;
    procedure TrainAndEvaluate;
    procedure ApplyPolicy;
    procedure RunChecks;
    function QueueIndexOf(const Name: string): Integer;
  public
    constructor Create(const ATraceFile: string = '');
    destructor Destroy; override;
    procedure Prepare;
    { Deals a new corpus over the same four queues and retrains. }
    procedure Resample(const ASeed: Int64);
    { Pins the gate; a negative value restores the automatic policy. }
    procedure SetGate(const AValue: Double);
    procedure DrawMatrix(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawGate(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    procedure DrawLabor(const Canvas: TLearnCanvas; const X, Y, W, H: Integer);
    function Report: string;

    function ClassCount: Integer;
    function ClassName(const Index: Integer): string;
    function ClassShort(const Index: Integer): string;
    function MatrixValue(const Row, Col: Integer): Integer;
    function RowTotal(const Row: Integer): Integer;
    function RowRecall(const Row: Integer): Double;
    function TestCount: Integer;
    function TrainCount: Integer;
    function VocabSize: Integer;
    function ThresholdCount: Integer;
    function ThresholdAt(const Index: Integer): Double;
    function CoverageAt(const Index: Integer): Double;
    function AccuracyAt(const Index: Integer): Double;
    function GateMax: Double;
    function Gate: Double;
    function GateIsAuto: Boolean;
    function Accuracy: Double;
    function Coverage: Double;
    function CoverageAccuracy: Double;
    function Floor: Double;
    function AutoRight: Double;
    function AutoWrong: Double;
    function Deflected: Double;
    function SavingMin: Double;
    function SavingMoney: Double;
    function SavingFTE: Double;
    function SavingPct: Double;
    function TopWords(const Index: Integer): string;
    function TicketsADay: Integer;
    function HandleMin: Double;
    function ReworkPerWrong: Double;
    function DeflectPerRight: Double;
    function LaborCost: Double;
    function DeflectShare: Double;
    function BeforeMin: Double;
  end;

implementation

function JoinTokens(const T: TTrTokens; const Sep: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(T) do
    begin
      if I > 0 then Result := Result + Sep;
      Result := Result + T[I];
    end;
end;

const
  QueueNames: array[0..3] of string = ('退款退货', '物流查询', '账号登录', '发票开票');
  QueueShort: array[0..3] of string = ('退款', '物流', '账号', '发票');
  QueueWeights: array[0..3] of Double = (0.34, 0.28, 0.20, 0.18);
  CorpusSize = 800;
  TrainShare = 0.70;
  TicketsPerDay = 1000;
  AHTMin = 6.5;         { agent minutes per ticket today }
  DeflectMin = 4.8;     { agent minutes the self-service answer avoids }
  ReworkMin = 3.0;      { extra minutes charged per wrongly auto-labelled ticket }
  LaborCostPerHour = 38.0;
  GateFloor = 0.97;     { the accuracy the policy must hold inside coverage }
  DeflectableShare = 0.42; { share of traffic self-service can actually close }
  GateSteps = 41;

const
  Products: array[0..7] of string = ('咖啡机', '显示器', '跑鞋', '洗衣机',
    '键盘', '电动车', '沙发', '耳机');
  Companies: array[0..5] of string = ('星辰贸易', '成都某某科技', '云图文化',
    '禾丰食品', 'highpeak 咨询', '致远物流');

  RefundTemplates: array[0..7] of string = (
    '刚买的%s坏了，想退货，订单 %s',
    '收到%s发现尺寸不对，申请退款 %s',
    '%s 这个订单我要退，钱什么时候能到账',
    '东西%s有质量问题，能不能换或者直接退',
    '退货地址发我一下，订单 %s 已经提交申请了',
    '包裹 %s 里的%s破损了，要求全额退款',
    '七天无理由退货运费谁承担，订单 %s',
    '%s 用了两天就出故障，退货流程怎么走');

  LogisticsTemplates: array[0..7] of string = (
    '订单 %s 什么时候能到，现在到哪了',
    '%s 的快递三天没动了，帮忙查一下物流',
    '麻烦看下 %s 的单号，物流信息一直没更新',
    '我买的%s显示已签收但是没收到，订单 %s',
    '快递员说放门口了，%s 找不到包裹',
    '物流显示中转站，%s 还要几天才派送',
    '%s 的包裹被退回了，是什么原因',
    '同城发货的 %s 为什么走了三天');

  AccountTemplates: array[0..7] of string = (
    '登录一直提示密码错误，账号 %s',
    '手机收不到验证码，登不进去 %s',
    '换了手机之后账号 %s 登录不上',
    '密码忘了怎么找回，账号是 %s',
    '账号 %s 被锁定了，怎么解锁',
    '异地登录提示风险，账号 %s 用不了',
    '换绑手机号要什么材料，账号 %s',
    '账号 %s 一直闪退，重新登录也没用');

  InvoiceTemplates: array[0..7] of string = (
    '订单 %s 要开发票，抬头是 %s',
    '发票信息填错了，能重开吗，订单 %s',
    '电子发票在哪下载，订单 %s',
    '需要开专票，公司 %s，订单 %s',
    '发票还没收到，%s 已经一周了',
    '订单 %s 的发票金额不对，要红冲',
    '能不能把发票改成公司抬头 %s',
    '报销要 PDF 发票，订单 %s 请重发');

  { Cross-queue phrases: real tickets mention a second topic in passing, which
    is where a bag-of-tokens model actually errs. Without them the accuracy
    looks better than it can ever be in production. }
  Ambiguous: array[0..3] of string = ('顺便问下发票能不能开', '想退货怎么弄',
    '物流到哪了', '登录一直失败');

  { Colloquial variants: customers rarely say the queue name. These carry the
    feature of the queue but not its vocabulary, which is exactly where a
    bag-of-tokens model starts to err. }
  CollRefund: array[0..3] of string = ('钱还没退回来呢', '不想要了，怎么处理',
    '这个能退吗，%s', '买错尺寸了，想换 %s');
  CollLogistics: array[0..3] of string = ('%s 在哪呢', '还没送到吗，%s',
    '几天了怎么一点动静都没有', '楼下没看到我的包裹');
  CollAccount: array[0..3] of string = ('进不去，账号 %s', '打不开，%s',
    '密码好像不对，%s', '换手机之后 %s 登不上');
  CollInvoice: array[0..3] of string = ('%s 要报销', '抬头要开公司，%s',
    '票子什么时候给我，%s', '把电子版发我，%s');

  Prefixes: array[0..5] of string = ('你好，', '在吗，', '客服您好，', '', '', '');
  Suffixes: array[0..5] of string = ('麻烦处理一下。', '在线等，谢谢。', '急！',
    '', '', '感谢。');

constructor TTriageDeskScene.Create(const ATraceFile: string = '');
begin
  inherited Create;
  FTraceFile := ATraceFile;
  ST('ctor.begin');
  FSeed := 20261128;
  FModel := TTrModel.Create;
  FChecks := TDemoChecks.Create;
  ST('ctor.done');
end;

destructor TTriageDeskScene.Destroy;
begin
  FChecks.Free;
  FModel.Free;
  inherited Destroy;
end;

procedure TTriageDeskScene.ST(const Stage: string);
begin
  if FTraceFile <> '' then
    TraceStage(FTraceFile, Stage);
end;

function TTriageDeskScene.NextUniform: Double;
begin
  FSeed := (FSeed * 1103515245 + 12345) mod 2147483648;
  Result := FSeed / 2147483648.0;
end;

function TTriageDeskScene.QueueIndexOf(const Name: string): Integer;
var
  I: Integer;
begin
  for I := 0 to High(FClasses) do
    if FClasses[I] = Name then Exit(I);
  Result := -1;
end;

function TTriageDeskScene.PickTemplate(const Queue: Integer): string;
var
  T, A, N: Integer;
  Order, Prod, Acct, Company: string;
  Colloquial: Boolean;
begin
  T := Trunc(NextUniform * 8);
  if T > 7 then T := 7;
  A := Trunc(NextUniform * 4);
  if A > 3 then A := 3;
  Colloquial := NextUniform < 0.55;
  N := 1000 + Trunc(NextUniform * 9000);
  Order := Char(Ord('A') + Trunc(NextUniform * 4)) + IntToStr(N);
  Prod := Products[Trunc(NextUniform * 8) mod 8];
  Acct := 'li' + IntToStr(Trunc(NextUniform * 900) + 100) + '_' +
    IntToStr(Trunc(NextUniform * 90) + 10);
  Company := Companies[Trunc(NextUniform * 6) mod 6];
  if Colloquial then
    begin
      T := T mod 4;
      case Queue of
        0: Result := Format(CollRefund[T], [Order, Prod]);
        1: Result := Format(CollLogistics[T], [Order, Prod]);
        2: Result := Format(CollAccount[T], [Acct]);
      else
        Result := Format(CollInvoice[T], [Order, Company]);
      end;
    end
  else
    case Queue of
      0: Result := Format(RefundTemplates[T], [Prod, Order]);
      1: Result := Format(LogisticsTemplates[T], [Order, Prod]);
      2: Result := Format(AccountTemplates[T], [Acct]);
    else
      Result := Format(InvoiceTemplates[T], [Order, Company]);
    end;
  Result := Prefixes[Trunc(NextUniform * 6) mod 6] + Result +
    Suffixes[Trunc(NextUniform * 6) mod 6];
  if NextUniform < 0.62 then
      Result := Result + '，另外' + Ambiguous[A] + '。';
end;

procedure TTriageDeskScene.GenerateCorpus;
var
  I, Q: Integer;
  U, Acc: Double;
  IsTrain: Boolean;
  NTrain, NTest: Integer;
begin
  SetLength(FAll, CorpusSize);
  NTrain := 0;
  NTest := 0;
  SetLength(FTrain, CorpusSize);
  SetLength(FTest, CorpusSize);
  for I := 0 to CorpusSize - 1 do
    begin
      U := NextUniform;
      Acc := 0;
      Q := 3;
      for Q := 0 to 3 do
        begin
          Acc := Acc + QueueWeights[Q];
          if U <= Acc then Break;
        end;
      FAll[I].Text := PickTemplate(Q);
      FAll[I].Queue := QueueNames[Q];
      { Split by a hash of the draw, so both halves see every template. }
      IsTrain := NextUniform < TrainShare;
      if IsTrain then
        begin
          FTrain[NTrain] := FAll[I];
          Inc(NTrain);
        end
      else
        begin
          FTest[NTest] := FAll[I];
          Inc(NTest);
        end;
    end;
  SetLength(FTrain, NTrain);
  SetLength(FTest, NTest);
  ST(Format('corpus.done train=%d test=%d', [NTrain, NTest]));
end;

procedure TTriageDeskScene.ApplyPolicy;
begin
  FPolicyEval := FModel.Evaluate(FTest, FPolicy);
  FEcon := TrTriageEconomics(TicketsPerDay, FPolicyEval.Coverage,
    FPolicyEval.CoverageAccuracy, DeflectableShare, AHTMin, DeflectPerRight,
    ReworkPerWrong, LaborCostPerHour);
end;

procedure TTriageDeskScene.TrainAndEvaluate;
var
  I, Best: Integer;
begin
  FModel.Train(FTrain);
  FClasses := FModel.ClassNames;
  FModel.Confusion(FTest, FMatrix);

  { Calibration sweep: the gate trades coverage for accuracy. }
  SetLength(FThresholds, GateSteps);
  for I := 0 to GateSteps - 1 do FThresholds[I] := I * 0.1;
  FModel.Calibration(FTest, FThresholds, FCoverage, FAccuracy);

  { Policy: the lowest gate that still holds the accuracy floor. Walking up
    from zero keeps the coverage as large as the floor allows. }
  FPolicyAuto := FThresholds[High(FThresholds)];
  Best := -1;
  for I := 0 to High(FThresholds) do
    if FCoverage[I] > 0 then
      if FAccuracy[I] >= GateFloor then
        begin
          FPolicyAuto := FThresholds[I];
          Best := I;
          Break;
        end;
  if Best < 0 then
    begin
      { Nothing clears the floor: fall back to the highest gate available. }
      FPolicyAuto := FThresholds[High(FThresholds)];
    end;

  FPolicy := FPolicyAuto;
  ApplyPolicy;
  FAllEval := FModel.Evaluate(FTest, 0);

  SetLength(FTrueTest, Length(FClasses));
  for I := 0 to High(FTrueTest) do FTrueTest[I] := 0;
  for I := 0 to High(FTest) do
    begin
      Best := QueueIndexOf(FTest[I].Queue);
      if Best >= 0 then Inc(FTrueTest[Best]);
    end;

  ST(Format('model.done vocab=%d acc=%.3f policy=%.2f cover=%.3f cacc=%.3f',
    [FModel.VocabSize, FAllEval.Accuracy, FPolicy, FPolicyEval.Coverage,
     FPolicyEval.CoverageAccuracy]));
end;

procedure TTriageDeskScene.Resample(const ASeed: Int64);
begin
  if ASeed = FSeed then Exit;
  FSeed := ASeed;
  ST('resample.begin');
  GenerateCorpus;
  TrainAndEvaluate;
  ST('resample.done');
end;

procedure TTriageDeskScene.SetGate(const AValue: Double);
begin
  if AValue < 0 then
      FPolicy := FPolicyAuto
  else
      FPolicy := AValue;
  ApplyPolicy;
  ST(Format('gate.set policy=%.2f cover=%.3f cacc=%.3f saving=%.1f',
    [FPolicy, FPolicyEval.Coverage, FPolicyEval.CoverageAccuracy,
     FEcon.SavingMin]));
end;

procedure TTriageDeskScene.RunChecks;
var
  I, J, N, RowSum, RowMax, Diag, Total, DiagAll: Integer;
  Monotone, RowsOk: Boolean;
  Toks: TTrTokens;
  Identity: Double;
  Top: TArray<string>;
  Manual, Auto: TTrEval;
begin
  { Deliberately made of characters that are not in the stop list, so the
    token count is a clean 2n-1 for n characters. }
  Toks := TrTokenize('退款处理');
  { Length() counts bytes on fpc (utf-8 string) and characters on Delphi, so the
    intended 2n-1 for n ideographs has to be spelled with Utf8Length here. }
  FChecks.Check('tokenize-cjk-unigram', Length(Toks) =
    2 * Utf8Length('退款处理') - 1,
    Format('%d tokens from 4 characters', [Length(Toks)]));
  FChecks.Check('tokenize-cjk-bigram',
    (Pos('退款', JoinTokens(Toks, '|')) > 0) and
    (Pos('款处', JoinTokens(Toks, '|')) > 0),
    'adjacent bigrams survive: ' + JoinTokens(Toks, '|'));
  Toks := TrTokenize('PS5 到手');
  FChecks.Check('tokenize-ascii-and-digits',
    (Pos('ps#', JoinTokens(Toks, '|')) > 0) and
    (Pos('PS', JoinTokens(Toks, '|')) = 0) and
    (Pos('5', JoinTokens(Toks, '|')) = 0),
    'ascii lowercased, digits collapse to #: ' + JoinTokens(Toks, '|'));
  Toks := TrTokenize('，。！？ 换行');
  FChecks.Check('tokenize-drops-punctuation',
    Pos('，', JoinTokens(Toks, '|')) = 0,
    'punctuation never becomes a token');

  FChecks.Check('corpus-split', (Length(FTrain) + Length(FTest) = CorpusSize)
    and (Length(FTrain) > CorpusSize div 2),
    Format('train %d, test %d', [Length(FTrain), Length(FTest)]));
  FChecks.Check('vocab-built', FModel.VocabSize > 150,
    Format('%d tokens in the vocabulary', [FModel.VocabSize]));
  FChecks.Check('four-queues', Length(FClasses) = 4,
    JoinTokens(FClasses, ' / '));
  FChecks.Check('accuracy', FPolicyEval.Docs > 0,
    Format('%d test tickets scored', [FPolicyEval.Docs]));
  FChecks.Check('accuracy-above-chance',
    FPolicyEval.CoverageAccuracy >= GateFloor,
    Format('inside coverage %.1f%% accuracy',
      [FPolicyEval.CoverageAccuracy * 100]));
  FChecks.Check('coverage-material',
    (FPolicyEval.Coverage > 0.35) and (FPolicyEval.Coverage <= 1.0),
    Format('gate %.1f covers %.0f%% of tickets', [FPolicy,
      FPolicyEval.Coverage * 100]));

  N := Length(FMatrix);
  FChecks.Check('matrix-square', (N = Length(FClasses)) and (N = 4),
    Format('%dx%d', [N, N]));
  Monotone := True;
  for I := 1 to High(FCoverage) do
    if FCoverage[I] > FCoverage[I - 1] + 1E-9 then Monotone := False;
  FChecks.Check('gate-monotone', Monotone,
    'coverage never rises when the gate rises');

  RowsOk := True;
  Total := 0;
  Diag := 0;
  for I := 0 to N - 1 do
    begin
      RowSum := 0;
      RowMax := 0;
      for J := 0 to N - 1 do
        begin
          RowSum := RowSum + FMatrix[I][J];
          Total := Total + FMatrix[I][J];
          if FMatrix[I][J] > FMatrix[I][RowMax] then RowMax := J;
        end;
      if RowMax = I then Inc(Diag);
      if RowSum <> FTrueTest[I] then RowsOk := False;
    end;
  FChecks.Check('matrix-rows-sum', RowsOk and (Total = Length(FTest)),
    Format('%d predictions over %d tickets', [Total, Length(FTest)]));
  FChecks.Check('diagonal-dominant', Diag = N,
    Format('%d of %d rows peak on their own queue', [Diag, N]));

  DiagAll := 0;
  for I := 0 to N - 1 do Inc(DiagAll, FMatrix[I][I]);
  FChecks.Check('diagonal-share', (DiagAll > 0) and (DiagAll <= Length(FTest)),
    Format('%d of %d land on the diagonal (%.0f%%)', [DiagAll, Length(FTest),
      DiagAll / Max(1, Length(FTest)) * 100]));

  { The hand-set gate has to behave like a gate: less coverage, no worse
    accuracy inside it. This is the check the combo box leans on. }
  Auto := FModel.Evaluate(FTest, FPolicyAuto);
  Manual := FModel.Evaluate(FTest, GateMax);
  FChecks.Check('gate-stricter-tighter',
    (Manual.Coverage <= Auto.Coverage + 1E-9) and
    ((Manual.Docs = 0) or
     (Manual.CoverageAccuracy >= Auto.CoverageAccuracy - 1E-9)),
    Format('auto %.0f%%/%.1f%% vs %.1f %.0f%%/%.1f%%', [Auto.Coverage * 100,
      Auto.CoverageAccuracy * 100, GateMax, Manual.Coverage * 100,
      Manual.CoverageAccuracy * 100]));

  Top := FModel.TopTokens(FClasses[0], 3);
  FChecks.Check('top-tokens', Length(Top) >= 2,
    JoinTokens(Top, ' / '));

  Identity := FEcon.SavingMin / 60.0 * LaborCostPerHour * 250.0;
  FChecks.CheckClose('money-identity', FEcon.SavingMoney, Identity, 1E-6);
  FChecks.Check('rework-charged', FEcon.AutoWrong > 0,
    Format('%.0f wrongly auto-labelled tickets per day', [FEcon.AutoWrong]));
  FChecks.Check('net-saving-positive', FEcon.SavingMin > 0,
    Format('%.0f agent minutes per day, %.2f FTE', [FEcon.SavingMin,
      FEcon.SavingFTE]));
  FChecks.Check('verdict', FEcon.Verdict = ivPass,
    Format('%.1f%% of the agent load', [FEcon.SavingPct * 100]));
  FChecks.Check('trace-file', FTraceFile <> '', 'stage trace enabled');
end;

{ ---------------------------------------------------------------- readings }

function TTriageDeskScene.ClassCount: Integer;
begin
  Result := Length(FClasses);
end;

function TTriageDeskScene.ClassName(const Index: Integer): string;
begin
  if (Index >= 0) and (Index < Length(FClasses)) then
      Result := FClasses[Index]
  else
      Result := '';
end;

function TTriageDeskScene.ClassShort(const Index: Integer): string;
begin
  if (Index >= 0) and (Index < Length(QueueShort)) then
      Result := QueueShort[Index]
  else
      Result := ClassName(Index);
end;

function TTriageDeskScene.MatrixValue(const Row, Col: Integer): Integer;
begin
  if (Row >= 0) and (Row < Length(FMatrix)) and (Col >= 0)
    and (Col < Length(FMatrix[Row])) then
      Result := FMatrix[Row][Col]
  else
      Result := 0;
end;

function TTriageDeskScene.RowTotal(const Row: Integer): Integer;
begin
  if (Row >= 0) and (Row < Length(FTrueTest)) then
      Result := FTrueTest[Row]
  else
      Result := 0;
end;

function TTriageDeskScene.RowRecall(const Row: Integer): Double;
begin
  if RowTotal(Row) > 0 then
      Result := MatrixValue(Row, Row) / RowTotal(Row)
  else
      Result := 0;
end;

function TTriageDeskScene.TestCount: Integer;
begin
  Result := Length(FTest);
end;

function TTriageDeskScene.TrainCount: Integer;
begin
  Result := Length(FTrain);
end;

function TTriageDeskScene.VocabSize: Integer;
begin
  Result := FModel.VocabSize;
end;

function TTriageDeskScene.ThresholdCount: Integer;
begin
  Result := Length(FThresholds);
end;

function TTriageDeskScene.ThresholdAt(const Index: Integer): Double;
begin
  if (Index >= 0) and (Index < Length(FThresholds)) then
      Result := FThresholds[Index]
  else
      Result := 0;
end;

function TTriageDeskScene.CoverageAt(const Index: Integer): Double;
begin
  if (Index >= 0) and (Index < Length(FCoverage)) then
      Result := FCoverage[Index]
  else
      Result := 0;
end;

function TTriageDeskScene.AccuracyAt(const Index: Integer): Double;
begin
  if (Index >= 0) and (Index < Length(FAccuracy)) then
      Result := FAccuracy[Index]
  else
      Result := 0;
end;

function TTriageDeskScene.GateMax: Double;
begin
  Result := FThresholds[High(FThresholds)];
end;

function TTriageDeskScene.Gate: Double;
begin
  Result := FPolicy;
end;

function TTriageDeskScene.GateIsAuto: Boolean;
begin
  Result := Abs(FPolicy - FPolicyAuto) < 1E-9;
end;

function TTriageDeskScene.Accuracy: Double;
begin
  Result := FAllEval.Accuracy;
end;

function TTriageDeskScene.Coverage: Double;
begin
  Result := FPolicyEval.Coverage;
end;

function TTriageDeskScene.CoverageAccuracy: Double;
begin
  Result := FPolicyEval.CoverageAccuracy;
end;

function TTriageDeskScene.Floor: Double;
begin
  Result := GateFloor;
end;

function TTriageDeskScene.AutoRight: Double;
begin
  Result := FEcon.AutoCorrect;
end;

function TTriageDeskScene.AutoWrong: Double;
begin
  Result := FEcon.AutoWrong;
end;

function TTriageDeskScene.Deflected: Double;
begin
  Result := FEcon.Deflected;
end;

function TTriageDeskScene.SavingMin: Double;
begin
  Result := FEcon.SavingMin;
end;

function TTriageDeskScene.SavingMoney: Double;
begin
  Result := FEcon.SavingMoney;
end;

function TTriageDeskScene.SavingFTE: Double;
begin
  Result := FEcon.SavingFTE;
end;

function TTriageDeskScene.SavingPct: Double;
begin
  Result := FEcon.SavingPct;
end;

function TTriageDeskScene.TicketsADay: Integer;
begin
  Result := TicketsPerDay;
end;

function TTriageDeskScene.HandleMin: Double;
begin
  Result := AHTMin;
end;

function TTriageDeskScene.ReworkPerWrong: Double;
begin
  Result := ReworkMin;
end;

function TTriageDeskScene.DeflectPerRight: Double;
begin
  Result := DeflectMin;
end;

function TTriageDeskScene.LaborCost: Double;
begin
  Result := LaborCostPerHour;
end;

function TTriageDeskScene.DeflectShare: Double;
begin
  Result := DeflectableShare;
end;

function TTriageDeskScene.BeforeMin: Double;
begin
  Result := TicketsPerDay * AHTMin;
end;

function TTriageDeskScene.TopWords(const Index: Integer): string;
var
  Top: TArray<string>;
  K, Used: Integer;
begin
  Result := '';
  if (Index < 0) or (Index >= Length(FClasses)) then Exit;
  Top := FModel.TopTokens(FClasses[Index], 8);
  Used := 0;
  for K := 0 to High(Top) do
    if (Length(Top[K]) >= 2) and (Pos('#', Top[K]) = 0) then
      begin
        if Used > 0 then Result := Result + '/';
        Result := Result + Top[K];
        Inc(Used);
        if Used >= 2 then Break;
      end;
end;

{ ----------------------------------------------------------------- charts }

procedure TTriageDeskScene.DrawMatrix(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  N, I, J, CellW, CellH, GX, GY, V, MaxRow, Bar, LabelW, RightW: Integer;
  RowY, Top, BlockH: Integer;
  Pct: Double;
  DiagAll: Integer;
begin
  { The matrix is the audit trail of the whole demo, so it gets the largest
    card and square cells. Grid and footnotes move as one block, centred in the
    card: pinning the grid to the top would leave a dead band at the bottom on
    a tall window. }
  N := Length(FMatrix);
  if N < 1 then Exit;

  LabelW := 46;
  RightW := 44;
  CellW := (W - LabelW - RightW) div N;
  if CellW < 24 then CellW := 24;
  CellH := CellW;
  if CellH * N + 120 > H then
    begin
      CellH := (H - 120) div N;
      if CellH < 26 then CellH := 26;
    end;

  BlockH := N * CellH + 96;
  Top := Y + 20;
  if BlockH + 12 < H then
      Top := Y + (H - BlockH) div 2;
  if Top < Y + 18 then Top := Y + 18;

  GX := X + LabelW;
  GY := Top + 18;

  { The header row rides on top of the grid, not on top of the card. }
  Canvas.DrawText('真实 ＼ 判读', X + 2, GY - 17, 9, VDemoMuted);
  for J := 0 to N - 1 do
    Canvas.DrawText(ClassShort(J), GX + J * CellW + 4, GY - 17, 9, VDemoMuted);

  for I := 0 to N - 1 do
    begin
      RowY := GY + I * CellH;
      Canvas.DrawText(ClassShort(I), X + 2, RowY + CellH div 2 - 9, 10,
        VDemoMuted);
      MaxRow := 1;
      for J := 0 to N - 1 do
        if FMatrix[I][J] > MaxRow then MaxRow := FMatrix[I][J];
      for J := 0 to N - 1 do
        begin
          V := FMatrix[I][J];
          Canvas.FillRect(GX + J * CellW + 2, RowY + 2,
            GX + (J + 1) * CellW - 2, RowY + CellH - 2, VDemoPanelAlt);
          Canvas.DrawText(IntToStr(V), GX + J * CellW + 7, RowY + 8, 11,
            IfThen(J = I, VDemoGreen, VDemoText));
          { Ink instead of colour: the strip shows how much of its row it holds. }
          if V > 0 then
            begin
              Bar := Round((CellW - 16) * V / MaxRow);
              Canvas.FillRect(GX + J * CellW + 8, RowY + CellH - 16,
                GX + J * CellW + 8 + Bar, RowY + CellH - 10,
                IfThen(J = I, VDemoGreen, VDemoRed));
            end;
        end;
      { Row recall in the margin: a row that peaks off the diagonal is exactly
        the queue a reviewer should argue about. }
      Canvas.DrawText(Format('%s%%', [DemoNum(RowRecall(I) * 100, 0)]),
        GX + N * CellW + 6, RowY + CellH div 2 - 9, 9,
        IfThen(RowRecall(I) >= 0.7, VDemoMuted, VDemoRed));
    end;

  Pct := 0;
  DiagAll := 0;
  for I := 0 to N - 1 do Inc(DiagAll, FMatrix[I][I]);
  if Length(FTest) > 0 then Pct := DiagAll / Length(FTest) * 100;
  RowY := GY + N * CellH + 8;

  Canvas.LineF(X + 2, RowY + 3, X + W - 4, RowY + 3, VDemoGrid, False);
  Canvas.DrawText(Format('对角线 %d 单判对，占 %s%%（右侧为该队列召回率）',
    [DiagAll, DemoNum(Pct, 1)]), X + 2, RowY + 10, 10, VDemoText);
  if RowY + 46 <= H then
    begin
      Canvas.DrawText('非对角格=错分流，红色越多人工返工越多',
        X + 2, RowY + 30, 9, VDemoMuted);
      Canvas.DrawText(Format('词表 %d 个词（单字+双字 gram），训练 %d 单',
        [FModel.VocabSize, Length(FTrain)]), X + 2, RowY + 46, 9, VDemoMuted);
    end;
  if RowY + 64 <= H then
      Canvas.DrawText('口语句式占 55%，另有 62% 的工单顺带问了第二个队列',
        X + 2, RowY + 62, 9, VDemoMuted);
end;
procedure TTriageDeskScene.DrawGate(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  I, PX, PY, PW, PH, X1, X2, GateX, Yf, Step, RowY: Integer;
  Lo, V: Double;

  { The two curves live in a narrow band near the top; a fixed 80..100 axis
    would flatten them into two straight lines. The axis therefore starts at
    the lowest reading, rounded down to a 5 point step. }
  function MapY(const Value: Double): Integer;
  var
    S: Double;
  begin
    S := (Value - Lo) / (1.0 - Lo);
    if S < 0 then S := 0;
    if S > 1 then S := 1;
    Result := PY + PH - Round(PH * S);
  end;

begin
  Canvas.DrawText('阈值越高越准，敢自动答的单也越少', X + 2, Y + 2, 10,
    VDemoMuted);

  Lo := 1.0;
  for I := 0 to High(FCoverage) do
    begin
      if FCoverage[I] > 0 then
        begin
          V := FCoverage[I];
          if V < Lo then Lo := V;
        end;
      if FAccuracy[I] > 0 then
        begin
          V := FAccuracy[I];
          if V < Lo then Lo := V;
        end;
    end;
  Lo := Min(Lo, GateFloor);
  Lo := Int(Lo * 20) / 20 - 0.01;
  if Lo < 0.70 then Lo := 0.70;

  PX := X + 42;
  PY := Y + 26;
  PW := W - 54;
  if PW < 80 then PW := 80;
  PH := H - 26 - 104;
  if PH < 90 then PH := 90;

  Canvas.FillRect(PX, PY, PX + PW, PY + PH, VDemoPanelAlt);
  for I := 0 to 4 do
    begin
      Canvas.LineF(PX, PY + PH * I div 4, PX + PW, PY + PH * I div 4,
        VDemoGrid, False);
      Canvas.DrawText(IntToStr(Round((Lo + (1.0 - Lo) * (4 - I) / 4) * 100)) + '%',
        X + 2, PY + PH * I div 4 - 7, 8, VDemoMuted);
    end;
  Canvas.LineF(PX, PY + PH, PX + PW, PY + PH, VDemoAxis, False);

  { The floor the policy has to hold, drawn as a dashed rule. }
  Yf := MapY(GateFloor);
  I := PX;
  while I < PX + PW do
    begin
      Canvas.FillRect(I, Yf, Min(I + 5, PX + PW), Yf + 1, VDemoMuted);
      Inc(I, 9);
    end;
  Canvas.DrawText(Format('门槛 %s%%', [DemoNum(GateFloor * 100, 0)]),
    PX + 4, Yf + 2, 8, VDemoMuted);

  Step := High(FThresholds);
  if Step < 1 then Step := 1;
  for I := 1 to Step do
    begin
      X1 := PX + Round(PW * (I - 1) / Step);
      X2 := PX + Round(PW * I / Step);
      if FCoverage[I] > 0 then
          Canvas.LineF(X1, MapY(FCoverage[I - 1]), X2, MapY(FCoverage[I]),
            VDemoBlue, False);
      Canvas.LineF(X1, MapY(FAccuracy[I - 1]), X2, MapY(FAccuracy[I]),
        VDemoAmber, False);
    end;

  { The gate in force, plus both readings at that point. }
  GateX := PX + Round(PW * FPolicy / GateMax);
  Canvas.LineF(GateX, PY, GateX, PY + PH, VDemoGreen, False);
  Canvas.FillRect(GateX - 2, MapY(FPolicyEval.Coverage) - 2, GateX + 3,
    MapY(FPolicyEval.Coverage) + 3, VDemoBlue);
  Canvas.FillRect(GateX - 2, MapY(FPolicyEval.CoverageAccuracy) - 2,
    GateX + 3, MapY(FPolicyEval.CoverageAccuracy) + 3, VDemoAmber);

  for I := 0 to 4 do
    Canvas.DrawText(DemoNum(GateMax * I / 4, 1),
      PX + PW * I div 4 - 8, PY + PH + 4, 8, VDemoMuted);

  RowY := PY + PH + 22;
  Canvas.DrawText(Format('阈值 %s：覆盖 %s%%，覆盖内 %s%%',
    [DemoNum(FPolicy, 1), DemoNum(FPolicyEval.Coverage * 100, 0),
     DemoNum(FPolicyEval.CoverageAccuracy * 100, 1)]),
    PX + 2, RowY, 10, VDemoGreen);
  Canvas.DrawText('蓝=自动覆盖率　橙=覆盖内准确率　虚线=97% 底线',
    PX + 2, RowY + 18, 9, VDemoMuted);

  { Why the model errs: the two strongest words of each queue. }
  RowY := RowY + 38;
  if RowY + 14 <= H - 4 then
    Canvas.DrawText(Format('判别词：%s=%s，%s=%s', [ClassShort(0), TopWords(0),
      ClassShort(1), TopWords(1)]), X + 2, RowY, 9, VDemoMuted);
  if RowY + 30 <= H - 4 then
    Canvas.DrawText(Format('　　　　%s=%s，%s=%s', [ClassShort(2), TopWords(2),
      ClassShort(3), TopWords(3)]), X + 2, RowY + 16, 9, VDemoMuted);
end;

procedure TTriageDeskScene.DrawLabor(const Canvas: TLearnCanvas;
  const X, Y, W, H: Integer);
var
  PX, PY, PW, BarH, Rem, Save: Integer;
  BaseMin, AfterMin, GrossMin, ReworkUsed, LinesTop: Double;
  Rows: TArray<string>;
  RowStep, I, TopPx: Integer;
begin
  { The labour bill: what the same thousand tickets cost before and after, with
    the rework for wrong labels charged back, so the saving is a net figure.
    The card is narrow, so every line below is written to fit its width. }
  Canvas.DrawText(Format('每天 %d 单，单均 %s 分钟', [TicketsPerDay,
    DemoNum(AHTMin, 1)]), X + 2, Y + 2, 10, VDemoMuted);

  BaseMin := TicketsPerDay * AHTMin;
  AfterMin := Max(0.0, BaseMin - FEcon.SavingMin);
  GrossMin := FEcon.Deflected * DeflectMin;
  ReworkUsed := FEcon.AutoWrong * ReworkMin;

  PX := X + 2;
  PY := Y + 30;
  PW := W - 10;
  if PW < 60 then PW := 60;
  BarH := 22;

  Canvas.DrawText('现状', X + 2, PY, 9, VDemoMuted);
  Canvas.FillRect(PX, PY + 16, PX + PW, PY + 16 + BarH, VDemoRed);
  Canvas.DrawText(DemoNum(BaseMin, 0) + ' 分钟/天', PX + 6, PY + 20, 10,
    VDemoText);

  Canvas.DrawText('分流后', X + 2, PY + 48, 9, VDemoMuted);
  Rem := Round(PW * AfterMin / Max(BaseMin, 1));
  Canvas.FillRect(PX, PY + 64, PX + Rem, PY + 64 + BarH, VDemoBlue);
  Save := Round(PW * FEcon.SavingMin / Max(BaseMin, 1));
  Canvas.FillRect(PX + Rem, PY + 64, PX + Rem + Save, PY + 64 + BarH,
    VDemoGreen);
  Canvas.DrawText(DemoNum(AfterMin, 0) + ' 分钟/天', PX + 6, PY + 68, 10,
    VDemoText);
  if Rem + Save < PW - 46 then
      Canvas.DrawText('净省', PX + Rem + 5, PY + 69, 8, VDemoPanel);

  Rows := [
    Format('可自助 %s%%：省 %s 分钟', [DemoNum(DeflectableShare * 100, 0),
      DemoNum(GrossMin, 0)]),
    Format('误判返工倒扣 %s 分钟', [DemoNum(ReworkUsed, 0)]),
    Format('净省 %s 分钟/天', [DemoNum(FEcon.SavingMin, 0)]),
    Format('= %s%% 的人工负荷', [DemoNum(FEcon.SavingPct * 100, 1)]),
    Format('%s 个 FTE、年 %s 万', [DemoNum(FEcon.SavingFTE, 2),
      DemoNum(FEcon.SavingMoney / 10000, 1)]),
    Format('分流 %s 单：%s 对 %s 错', [DemoNum(FEcon.AutoCorrect +
      FEcon.AutoWrong, 0), DemoNum(FEcon.AutoCorrect, 0),
      DemoNum(FEcon.AutoWrong, 0)]),
    Format('其中真关掉 %s 单/天', [DemoNum(FEcon.Deflected, 0)]),
    Format('（%s 元/小时，250 天）', [DemoNum(LaborCostPerHour, 0)])];

  TopPx := PY + 64 + BarH + 16;
  { 14 px is the box a 9 pt line really needs, plus a 4 px skirt above the card
    edge; with only 12 px the last row was accepted by the guard and then painted
    half outside the card. }
  RowStep := (H - 4 - 14 - TopPx) div Length(Rows);
  if RowStep > 26 then RowStep := 26;
  if RowStep < 13 then RowStep := 13;
  for I := 0 to High(Rows) do
      if TopPx + I * RowStep + 14 <= H - 4 then
          Canvas.DrawText(Rows[I], X + 2, TopPx + I * RowStep, 9,
            IfThen(I >= 2, VDemoText, VDemoMuted));
  LinesTop := 0;
end;
function TTriageDeskScene.Report: string;
begin
  ST('report.begin');
  Result := FChecks.Report;
  ST('report.done');
end;

procedure TTriageDeskScene.Prepare;
begin
  ST('prepare.begin');
  GenerateCorpus;
  TrainAndEvaluate;
  RunChecks;
  ST('prepare.checks.done');
end;

end.
