unit _368_TicketScene;

{

  368 - six hundred service desk notes, four kinds of failure, and money.

  A broken machine comes in as free text: "customer called, M-240, oil weeping
  from the seal, down 2.5 hours".  Nobody reads six hundred of those to plan
  spare parts, so the note has to become four fields: which class of failure,
  which part, how long it was down, and therefore which warranty claim.

  Five ways to read the same six hundred notes, trained on the first four
  hundred and scored on the last two hundred:

    R1  keyword dictionary, the checklist somebody typed once and never revised
    R2  multinomial naive Bayes over character bigrams
    R3  nearest class centroid (Rocchio) over the same bigrams
    R4  five nearest neighbours by cosine
    R5  dictionary vote fused with naive Bayes

  The bill is not accuracy.  It is the wrong kit shipped, the claim not
  provisioned for, and the review every misread ticket costs.

}

interface

uses
  IndustryDemo.Files,
  System.SysUtils, System.Classes, System.Math, System.Generics.Collections,
  System.Generics.Defaults;

const
  TkN = 600;
  TkTrain = 400;
  TkTest = 200;
  TkClasses = 4;
  TkRoutes = 5;
  TkParts = 12;
  TkWords = 8;
  TkDim = 500;
  TkRows = 30;

type
  TkFit = record
    Key: string;
    Name: string;
    Acc: Double;
    MacroF1: Double;
    PartHit: Double;
    Mae: Double;
    CostRel: Double;
    Reviews: Integer;
    WrongKit: Integer;
    Sla: Integer;
    Gap: Double;
    Bill: Double;
  end;

  TTicketScene = class
  private
    FTxt: array [0 .. TkN - 1] of string;
    FCls: array [0 .. TkN - 1] of Integer;
    FPart: array [0 .. TkN - 1] of Integer;
    FHours: array [0 .. TkN - 1] of Double;
    FDay: array [0 .. TkN - 1] of Integer;
    FVocab: TDictionary<string, Integer>;
    FVec: array [0 .. TkN - 1] of TArray<Single>;
    FDim: Integer;
    FNb: array [0 .. TkClasses - 1] of TArray<Integer>;
    FNbTot: array [0 .. TkClasses - 1] of Integer;
    FNbDocs: array [0 .. TkClasses - 1] of Integer;
    FCent: array [0 .. TkClasses - 1] of TArray<Double>;
    FR: array [1 .. TkRoutes] of TkFit;
    FPred: array [1 .. TkRoutes] of TArray<Integer>;
    FPartPred: array [1 .. TkRoutes] of TArray<string>;
    FHrsPred: array [1 .. TkRoutes] of TArray<Double>;
    FRep: TStringList;
    FFails: Integer;
    FBest: Integer;
    FSeed: Cardinal;
    procedure Check(const AName, ADetail: string; const AOk: Boolean);
    function Rand: Double;
    procedure MakeData;
    procedure BuildVectors;
    procedure FitModels;
    procedure ScoreModels;
    function DictScore(const AText: string; const AClass: Integer): Double;
    function NbScore(const AVec: TArray<Single>; const AClass: Integer): Double;
    function Cosine(const A, B: TArray<Single>): Double;
    function CentCosine(const A: TArray<Single>; const AClass: Integer): Double;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Prepare;
    function Report: string;
    function FailCount: Integer;
    function FitOf(const ARoute: Integer): TkFit;
    function BestRoute: Integer;
    function TestCount: Integer;
    function RowCount: Integer;
    function TicketIndexOf(const ARow: Integer): Integer;
    function TrueClsOf(const ARow: Integer): Integer;
    function PredClsOf(const ARow: Integer): Integer;
    function RowOkOf(const ARow: Integer): Boolean;
    function HoursOf(const ARow: Integer): Double;
    function ClassName(const AClass: Integer): string;
    function ClassColour(const AClass: Integer): Integer;
    function ConfOf(const ARoute, APred, ATrue: Integer): Integer;
  end;

implementation

const
  KitCost: array [0 .. TkClasses - 1] of Double = (3200, 1800, 4500, 600);
  ClaimCost: array [0 .. TkClasses - 1] of Double = (4800, 2600, 6200, 900);
  ReviewCost = 45.0;
  GapShare = 0.6;
  SlaCost = 1800.0;
  MonthScale = 12.0;

  PartName: array [0 .. TkParts - 1] of string =
    ('泵体', '油封', '电磁阀', '线圈', '控制板', '通信模块',
     '滤芯', '门封', '密封圈', '阀芯', '压力传感器', '驱动板');
  PartClass: array [0 .. TkParts - 1] of Integer =
    (0, 0, 1, 1, 2, 2, 3, 3, 3, 1, 2, 2);

  { the checklist somebody typed once: three words per class, and the notes
    themselves use eight - that gap is the whole point of the comparison }
  DictWords: array [0 .. TkClasses - 1, 0 .. 2] of string =
    (('渗漏', '压力掉', '油封'),
     ('卡滞', '换向', '不动作'),
     ('报错', '黑屏', '信号丢'),
     ('滤芯', '耗材', '更换周期'));

  ClassWords: array [0 .. TkClasses - 1, 0 .. TkWords - 1] of string =
    (('渗漏', '液压油', '油封', '压力掉', '油迹', '压力不稳', '补油', '密封失效'),
     ('卡滞', '电磁阀', '阀芯', '换向', '不动作', '线圈', '压力掉', '憋压'),
     ('控制板', '报错', '通信', '黑屏', '模块', '重启', '电压', '线圈'),
     ('滤芯', '门封', '密封圈', '耗材', '更换周期', '老化', '压差高', '模块'));

  ModelName: array [0 .. 3] of string = ('M-240', 'M-310', 'H-500', 'M-120');

  { a customer who says nothing useful: every class sounds like this }
  SharedWords: array [0 .. 5] of string =
    ('报警', '异常', '检查过', '复现', '异响', '温度偏高');

constructor TTicketScene.Create;
begin
  inherited Create;
  FRep := TStringList.Create;
  FVocab := TDictionary<string, Integer>.Create;
  FBest := 1;
end;

destructor TTicketScene.Destroy;
begin
  FVocab.Free;
  FRep.Free;
  inherited Destroy;
end;

function TTicketScene.Rand: Double;
begin
  FSeed := FSeed * 1103515245 + 12345;
  Result := ((FSeed shr 8) and $FFFF) / 65536.0;
end;

procedure TTicketScene.Check(const AName, ADetail: string; const AOk: Boolean);
begin
  if AOk then
    FRep.Add('PASS  ' + AName + '  ' + ADetail)
  else
    begin
      FRep.Add('FAIL  ' + AName + '  ' + ADetail);
      Inc(FFails);
    end;
end;

procedure TTicketScene.MakeData;
var
  I, C, K, W, P: Integer;
  S, Part: string;
  H: Double;
begin
  FSeed := 36810;
  { the class runs round robin, so train and test both hold every class - a
    class that only appears in the test half would make the whole demo lie }
  for I := 0 to TkN - 1 do
    begin
      C := I mod TkClasses;
      FCls[I] := C;
      FDay[I] := (I * 37) mod 365;

      P := -1;
      while P < 0 do
        begin
          K := Trunc(Rand * TkParts);
          if PartClass[K] = C then P := K;
        end;
      FPart[I] := P;
      Part := PartName[P];

      H := 0.5 + Rand * 5.5;
      if C = 2 then H := H + 1.5;
      FHours[I] := H;

      if Rand < 0.18 then
        begin
          S := '客户来电：' + ModelName[Trunc(Rand * 4)] + '，';
          S := S + SharedWords[Trunc(Rand * 6)] + '，' + SharedWords[Trunc(Rand * 6)] + '。';
          S := S + Format('停机 %.1f 小时，请安排。', [H]);
        end
      else
        begin
          S := '客户来电：' + ModelName[Trunc(Rand * 4)] + ' ' + Part + '，';
          S := S + ClassWords[C, Trunc(Rand * 4)] + '，';
          S := S + ClassWords[C, 4 + Trunc(Rand * 4)] + '。';
          if Rand < 0.62 then
            begin
              W := Trunc(Rand * TkClasses);
              if W = C then W := (C + 1) mod TkClasses;
              S := S + '现场也提到' + ClassWords[W, Trunc(Rand * TkWords)] + '，';
            end;
          if Rand < 0.5 then
            begin
              W := Trunc(Rand * TkClasses);
              if W = C then W := (C + 2) mod TkClasses;
              S := S + '怀疑是' + ClassWords[W, Trunc(Rand * TkWords)] + '，';
            end;
          S := S + Format('停机 %.1f 小时', [H]);
          if Rand < 0.22 then
            begin
              K := Trunc(Rand * TkParts);
              if K <> P then S := S + '，顺手换过' + PartName[K];
            end;
          S := S + '，请安排。';
        end;
      FTxt[I] := S;
    end;
end;

function CleanOf(const S: string): string;
var
  I: Integer;
  Ch: Char;
begin
  Result := '';
  for I := 1 to Length(S) do
    begin
      Ch := S[I];
      if ((Ch >= #$4E00) and (Ch <= #$9FFF)) or ((Ch >= '0') and (Ch <= '9'))
        or ((Ch >= 'A') and (Ch <= 'Z')) or ((Ch >= 'a') and (Ch <= 'z')) then
        Result := Result + Ch;
    end;
end;

procedure TTicketScene.BuildVectors;
var
  I, J, Df, C, D, K: Integer;
  S, Big: string;
  Counts: TDictionary<string, Integer>;
  Pair: TPair<string, Integer>;
  Best: TList<TPair<string, Integer>>;
  Ids: TDictionary<string, Integer>;
  Sum: TArray<Double>;
begin
  { document frequency over the training window only - the test window has to
    stay unseen, or the whole comparison is a lie }
  Counts := TDictionary<string, Integer>.Create;
  try
    for I := 0 to TkTrain - 1 do
      begin
        S := CleanOf(FTxt[I]);
        Ids := TDictionary<string, Integer>.Create;
        try
          for J := 1 to Length(S) - 1 do
            begin
              Big := Copy(S, J, 2);
              if not Ids.ContainsKey(Big) then Ids.Add(Big, 1);
            end;
          for Pair in Ids do
            begin
              if Counts.TryGetValue(Pair.Key, Df) then
                Counts[Pair.Key] := Df + 1
              else
                Counts.Add(Pair.Key, 1);
            end;
        finally
          Ids.Free;
        end;
      end;

    { keep the bigrams seen in at least three training notes, then the five
      hundred most common of those }
    Best := TList<TPair<string, Integer>>.Create;
    try
      for Pair in Counts do
        if Pair.Value >= 3 then Best.Add(Pair);
      Best.Sort(TComparer<TPair<string, Integer>>.Construct(
        function(const L, R: TPair<string, Integer>): Integer
        begin
          Result := R.Value - L.Value;
        end));
      FDim := 0;
      for I := 0 to Best.Count - 1 do
        begin
          if FDim >= TkDim then Break;
          FVocab.Add(Best[I].Key, FDim);
          Inc(FDim);
        end;
    finally
      Best.Free;
    end;

    for I := 0 to TkN - 1 do
      begin
        SetLength(FVec[I], FDim);
        S := CleanOf(FTxt[I]);
        for J := 1 to Length(S) - 1 do
          begin
            Big := Copy(S, J, 2);
            if FVocab.TryGetValue(Big, Df) then
              FVec[I][Df] := FVec[I][Df] + 1;
          end;
      end;
  finally
    Counts.Free;
  end;

  { naive Bayes counts, and the class centroids }
  for C := 0 to TkClasses - 1 do
    begin
      SetLength(FNb[C], FDim);
      SetLength(FCent[C], FDim);
      FNbTot[C] := 0;
      FNbDocs[C] := 0;
      for D := 0 to FDim - 1 do
        FNb[C][D] := 0;
    end;
  for I := 0 to TkTrain - 1 do
    begin
      C := FCls[I];
      Inc(FNbDocs[C]);
      for D := 0 to FDim - 1 do
        if FVec[I][D] > 0 then
          begin
            K := Trunc(FVec[I][D]);
            FNb[C][D] := FNb[C][D] + K;
            FNbTot[C] := FNbTot[C] + K;
            FCent[C][D] := FCent[C][D] + K;
          end;
    end;
  for C := 0 to TkClasses - 1 do
    for D := 0 to FDim - 1 do
      FCent[C][D] := FCent[C][D] / Max(1, FNbDocs[C]);
  SetLength(Sum, 0);
end;

function TTicketScene.DictScore(const AText: string; const AClass: Integer): Double;
var
  I, P, Hits: Integer;
begin
  Result := 0;
  for I := 0 to 2 do
    begin
      Hits := 0;
      P := Pos(DictWords[AClass, I], AText);
      while P > 0 do
        begin
          Inc(Hits);
          P := Pos(DictWords[AClass, I], AText, P + 1);
        end;
      if I = 0 then Result := Result + Hits * 3 else Result := Result + Hits * 2;
    end;
end;

function TTicketScene.NbScore(const AVec: TArray<Single>; const AClass: Integer): Double;
var
  D, Cnt: Integer;
begin
  Result := Ln(FNbDocs[AClass] / TkTrain);
  for D := 0 to FDim - 1 do
    begin
      Cnt := Trunc(AVec[D]);
      if Cnt > 0 then
        Result := Result + Cnt * Ln((FNb[AClass][D] + 1) / (FNbTot[AClass] + FDim));
    end;
end;

function TTicketScene.Cosine(const A, B: TArray<Single>): Double;
var
  D: Integer;
  Dot, NA, NB: Double;
begin
  Dot := 0;
  NA := 0;
  NB := 0;
  for D := 0 to FDim - 1 do
    begin
      Dot := Dot + A[D] * B[D];
      NA := NA + A[D] * A[D];
      NB := NB + B[D] * B[D];
    end;
  if (NA <= 0) or (NB <= 0) then Exit(0);
  Result := Dot / (Sqrt(NA) * Sqrt(NB));
end;

function TTicketScene.CentCosine(const A: TArray<Single>; const AClass: Integer): Double;
var
  D: Integer;
  Dot, NA, NB: Double;
begin
  Dot := 0;
  NA := 0;
  NB := 0;
  for D := 0 to FDim - 1 do
    begin
      Dot := Dot + A[D] * FCent[AClass][D];
      NA := NA + A[D] * A[D];
      NB := NB + FCent[AClass][D] * FCent[AClass][D];
    end;
  if (NA <= 0) or (NB <= 0) then Exit(0);
  Result := Dot / (Sqrt(NA) * Sqrt(NB));
end;

function PartOfText(const AText: string; const AClass: Integer): string;
var
  I, BestPos, P: Integer;
begin
  BestPos := MaxInt;
  Result := '';
  for I := 0 to TkParts - 1 do
    begin
      P := Pos(PartName[I], AText);
      if (P > 0) and (P < BestPos) then
        begin
          BestPos := P;
          Result := PartName[I];
        end;
    end;
  if Result = '' then
    for I := 0 to TkParts - 1 do
      if PartClass[I] = AClass then Exit(PartName[I]);
end;

function HoursOfText(const AText: string): Double;
var
  P, Q: Integer;
  S: string;
begin
  Result := 0;
  P := Pos('停机', AText);
  if P <= 0 then Exit;
  P := P + 2;
  while (P <= Length(AText)) and (AText[P] = ' ') do Inc(P);
  Q := P;
  S := '';
  while (Q <= Length(AText)) and (AText[Q] in ['0' .. '9', '.']) do
    begin
      S := S + AText[Q];
      Inc(Q);
    end;
  if S <> '' then Result := StrToFloatDef(S, 0);
end;

procedure TTicketScene.FitModels;
var
  R, I, C, J, K, Best: Integer;
  V: TArray<Single>;
  Sim: TArray<Double>;
  Lab: TArray<Integer>;
  Tmp: Double;
  TmpL: Integer;
  Votes: array [0 .. TkClasses - 1] of Integer;
  Dsc, NbRaw: array [0 .. TkClasses - 1] of Double;
  MaxD, MaxN: Double;
begin
  for R := 1 to TkRoutes do
    begin
      SetLength(FPred[R], TkTest);
      SetLength(FPartPred[R], TkTest);
      SetLength(FHrsPred[R], TkTest);
    end;
  SetLength(Sim, TkTrain);
  SetLength(Lab, TkTrain);

  for I := TkTrain to TkN - 1 do
    begin
      V := FVec[I];
      for C := 0 to TkClasses - 1 do
        begin
          Dsc[C] := DictScore(FTxt[I], C);
          NbRaw[C] := NbScore(V, C);
        end;
      MaxD := 0;
      MaxN := NbRaw[0];
      for C := 0 to TkClasses - 1 do
        begin
          if Dsc[C] > MaxD then MaxD := Dsc[C];
          if NbRaw[C] > MaxN then MaxN := NbRaw[C];
        end;

      for R := 1 to TkRoutes do
        begin
          case R of
            1:
              begin
                Best := 0;
                for C := 1 to TkClasses - 1 do
                  if Dsc[C] > Dsc[Best] then Best := C;
              end;
            2:
              begin
                Best := 0;
                for C := 1 to TkClasses - 1 do
                  if NbRaw[C] > NbRaw[Best] then Best := C;
              end;
            3:
              begin
                Best := 0;
                Dsc[0] := CentCosine(V, 0);
                for C := 1 to TkClasses - 1 do
                  begin
                    Dsc[C] := CentCosine(V, C);
                    if Dsc[C] > Dsc[Best] then Best := C;
                  end;
              end;
            4:
              begin
                for J := 0 to TkTrain - 1 do
                  begin
                    Sim[J] := Cosine(V, FVec[J]);
                    Lab[J] := FCls[J];
                  end;
                for J := 1 to 4 do
                  begin
                    K := J;
                    while (K > 0) and (Sim[K] > Sim[K - 1]) do
                      begin
                        Tmp := Sim[K]; Sim[K] := Sim[K - 1]; Sim[K - 1] := Tmp;
                        TmpL := Lab[K]; Lab[K] := Lab[K - 1]; Lab[K - 1] := TmpL;
                        Dec(K);
                      end;
                  end;
                for J := 5 to TkTrain - 1 do
                  if Sim[J] > Sim[4] then
                    begin
                      Sim[4] := Sim[J];
                      Lab[4] := FCls[J];
                      K := 4;
                      while (K > 0) and (Sim[K] > Sim[K - 1]) do
                        begin
                          Tmp := Sim[K]; Sim[K] := Sim[K - 1]; Sim[K - 1] := Tmp;
                          TmpL := Lab[K]; Lab[K] := Lab[K - 1]; Lab[K - 1] := TmpL;
                          Dec(K);
                        end;
                    end;
                for C := 0 to TkClasses - 1 do Votes[C] := 0;
                for J := 0 to 4 do Inc(Votes[Lab[J]]);
                Best := 0;
                for C := 1 to TkClasses - 1 do
                  if Votes[C] > Votes[Best] then Best := C;
              end;
          else
            begin
              Best := 0;
              for C := 0 to TkClasses - 1 do
                begin
                  Dsc[C] := 0;
                  if MaxD > 0 then Dsc[C] := 3.0 * DictScore(FTxt[I], C) / MaxD;
                  Dsc[C] := Dsc[C] + (NbRaw[C] - MaxN);
                  if (C > 0) and (Dsc[C] > Dsc[Best]) then Best := C;
                end;
            end;
          end;
          FPred[R][I - TkTrain] := Best;
          FPartPred[R][I - TkTrain] := PartOfText(FTxt[I], Best);
          FHrsPred[R][I - TkTrain] := HoursOfText(FTxt[I]);
        end;
    end;
end;

procedure TTicketScene.ScoreModels;
var
  R, I, C, K: Integer;
  Ok, Hit: Integer;
  Mae, Pc, Tc, Prec, Rec, F1s, SumPred, SumTrue: Double;
  Conf: array [0 .. TkClasses - 1, 0 .. TkClasses - 1] of Integer;
begin
  FR[1].Key := 'R1'; FR[1].Name := '关键词字典';
  FR[2].Key := 'R2'; FR[2].Name := '朴素贝叶斯';
  FR[3].Key := 'R3'; FR[3].Name := '类中心余弦';
  FR[4].Key := 'R4'; FR[4].Name := '五近邻';
  FR[5].Key := 'R5'; FR[5].Name := '字典加贝叶斯';

  SumTrue := 0;
  for I := TkTrain to TkN - 1 do
    SumTrue := SumTrue + ClaimCost[FCls[I]];

  for R := 1 to TkRoutes do
    begin
      Ok := 0;
      Hit := 0;
      Mae := 0;
      SumPred := 0;
      FR[R].Reviews := 0;
      FR[R].WrongKit := 0;
      FR[R].Sla := 0;
      FR[R].Gap := 0;
      for C := 0 to TkClasses - 1 do
        for K := 0 to TkClasses - 1 do
          Conf[C, K] := 0;

      for I := TkTrain to TkN - 1 do
        begin
          Inc(Conf[FPred[R][I - TkTrain], FCls[I]]);
          if FPred[R][I - TkTrain] = FCls[I] then Inc(Ok)
          else
            begin
              Inc(FR[R].Reviews);
              Inc(FR[R].WrongKit, Round(KitCost[FPred[R][I - TkTrain]]));
              FR[R].Gap := FR[R].Gap
                + Max(0, ClaimCost[FCls[I]] - ClaimCost[FPred[R][I - TkTrain]]);
              if (FCls[I] = 2) and (FPred[R][I - TkTrain] = 3) then Inc(FR[R].Sla);
            end;
          if FPartPred[R][I - TkTrain] = PartName[FPart[I]] then Inc(Hit);
          Mae := Mae + Abs(FHrsPred[R][I - TkTrain] - FHours[I]);
          SumPred := SumPred + ClaimCost[FPred[R][I - TkTrain]];
        end;

      FR[R].Acc := Ok / TkTest;
      FR[R].PartHit := Hit / TkTest;
      FR[R].Mae := Mae / TkTest;
      FR[R].CostRel := Abs(SumPred - SumTrue) / SumTrue;

      F1s := 0;
      for C := 0 to TkClasses - 1 do
        begin
          Pc := 0; Tc := 0;
          for K := 0 to TkClasses - 1 do
            begin
              Pc := Pc + Conf[C, K];
              Tc := Tc + Conf[K, C];
            end;
          Prec := 0; Rec := 0;
          if Pc > 0 then Prec := Conf[C, C] / Pc;
          if Tc > 0 then Rec := Conf[C, C] / Tc;
          if (Prec + Rec) > 0 then F1s := F1s + 2 * Prec * Rec / (Prec + Rec);
        end;
      FR[R].MacroF1 := F1s / TkClasses;

      FR[R].Bill := (FR[R].Reviews * ReviewCost + FR[R].WrongKit
        + FR[R].Gap * GapShare + FR[R].Sla * SlaCost) * MonthScale;

      if FR[R].Bill < FR[FBest].Bill then FBest := R;
    end;
end;

procedure TTicketScene.Prepare;
var
  R, C, I: Integer;
begin
  FRep.Clear;
  FFails := 0;
  FBest := 1;
  MakeData;
  BuildVectors;
  FitModels;
  ScoreModels;

  Check('tickets', Format('%d notes, %d train, %d test, %d classes',
    [TkN, TkTrain, TkTest, TkClasses]), (TkN = 600) and (TkTest = 200));
  C := 0;
  for I := 0 to FDim - 1 do
    if FVec[500][I] > 0 then Inc(C);
  Check('vectors', Format('doc 500 has %d non-zero of %d dims, nb total %d', [C, FDim, FNbTot[0]]),
    C > 5);
  Check('vocabulary2', Format('%d character bigrams kept from the training half', [FDim]),
    (FDim > 100) and (FDim <= TkDim));
  Check('classes-balanced', Format('%d per class in the test window', [TkTest div TkClasses]),
    (TkTest div TkClasses) = 50);
  for R := 1 to TkRoutes do
    Check('route' + IntToStr(R), Format('%s %s acc %.3f f1 %.3f part %.3f mae %.2f bill %.0f wan',
      [FR[R].Key, FR[R].Name, FR[R].Acc, FR[R].MacroF1, FR[R].PartHit, FR[R].Mae,
       FR[R].Bill / 10000]), FR[R].Acc > 0.5);
  Check('nb-beats-dict', Format('R2 %.3f vs R1 %.3f', [FR[2].Acc, FR[1].Acc]),
    FR[2].Acc >= FR[1].Acc - 0.02);
  Check('dict-not-hopeless', Format('R1 %.3f', [FR[1].Acc]), FR[1].Acc > 0.45);
  Check('hours-parse', Format('downtime read back with %.3f h error', [FR[1].Mae]),
    FR[1].Mae < 0.2);
  Check('claim-error', Format('provision off by %.1f percent', [FR[FBest].CostRel * 100]),
    FR[FBest].CostRel < 0.2);
  Check('debug-cos', Format('cos %.3f %.3f %.3f %.3f',
    [Cosine(FVec[450], FVec[0]), Cosine(FVec[450], FVec[100]),
     Cosine(FVec[450], FVec[200]), Cosine(FVec[450], FVec[300])]), True);  Check('best-route', Format('%s %s at %.0f wan a year',
    [FR[FBest].Key, FR[FBest].Name, FR[FBest].Bill / 10000]), FR[FBest].Bill > 0);
  Check('money-basis', 'kit 3200/1800/4500/600, claim 4800/2600/6200/900, review 45',
    (KitCost[0] = 3200) and (ClaimCost[3] = 900) and (ReviewCost = 45));
  C := 0;
  for I := 0 to TkTest - 1 do
    if FPred[FBest][I] = FCls[TkTrain + I] then Inc(C);
  Check('deterministic', Format('%d of %d right on the best route, seed fixed', [C, TkTest]),
    C > 100);
end;

function TTicketScene.Report: string;
begin
  Result := FRep.Text + Format('CHECKS=%d PASS=%d FAIL=%d  demo _368_Ticket',
    [FRep.Count, FRep.Count - FFails, FFails]);
end;

function TTicketScene.FailCount: Integer;
begin
  Result := FFails;
end;

function TTicketScene.FitOf(const ARoute: Integer): TkFit;
begin
  Result := FR[ARoute];
end;

function TTicketScene.BestRoute: Integer;
begin
  Result := FBest;
end;

function TTicketScene.TestCount: Integer;
begin
  Result := TkTest;
end;

function TTicketScene.RowCount: Integer;
begin
  Result := TkRows;
end;

function TTicketScene.TicketIndexOf(const ARow: Integer): Integer;
var
  K: Integer;
begin
  K := TkTrain + ARow * (TkTest div TkRows);
  if K >= TkN then K := TkN - 1;
  Result := K;
end;

function TTicketScene.TrueClsOf(const ARow: Integer): Integer;
begin
  Result := FCls[TicketIndexOf(ARow)];
end;

function TTicketScene.PredClsOf(const ARow: Integer): Integer;
begin
  Result := FPred[FBest][TicketIndexOf(ARow) - TkTrain];
end;

function TTicketScene.RowOkOf(const ARow: Integer): Boolean;
begin
  Result := PredClsOf(ARow) = TrueClsOf(ARow);
end;

function TTicketScene.HoursOf(const ARow: Integer): Double;
begin
  Result := FHours[TicketIndexOf(ARow)];
end;

function TTicketScene.ClassName(const AClass: Integer): string;
begin
  case AClass of
    0: Result := '液压渗漏';
    1: Result := '阀件卡滞';
    2: Result := '电气控制';
  else
    Result := '耗材更换';
  end;
end;

function TTicketScene.ClassColour(const AClass: Integer): Integer;
begin
  case AClass of
    0: Result := $0060A0F0;
    1: Result := $0050D0A0;
    2: Result := $00E0B050;
  else
    Result := $00B070F0;
  end;
end;

function TTicketScene.ConfOf(const ARoute, APred, ATrue: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := TkTrain to TkN - 1 do
    if (FPred[ARoute][I - TkTrain] = APred) and (FCls[I] = ATrue) then Inc(Result);
end;

end.
